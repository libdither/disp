#!/usr/bin/env python
"""Deterministic unit tests for Continuous RSI Phase 0 infrastructure."""

from __future__ import annotations

from http.server import ThreadingHTTPServer
import json
from pathlib import Path
import subprocess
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
from rsi.checker_gate import (
    maybe_compact_witness,
    parse_witness_export_output,
    run_checker_benchmark,
    score_checker_benchmarks,
    theorem_was_verified,
    validate_checker_proposal,
    verify_checker_proposal,
)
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
from rsi.gate import collect_diff_paths, run_gate
from rsi.watchdog import (
    build_history_view,
    collect_blackboard_snapshot,
    collect_hub_blackboard_sync_snapshots,
    collect_hub_snapshot,
    collect_hub_sync_snapshot,
    evaluate_circuit_breakers,
    make_history_point,
    run_once,
)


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

        r1_min = classify_diff_paths([
            "core/min_kernel.disp",
            "core/min_kernel.lock.json",
            "core/export_min.py",
            "core/verify_min.sh",
            "core/fast_lift.py",
            "core/export_witness.py",
        ])
        self.assertTrue(r1_min["blocked"])
        self.assertEqual(len(r1_min["tier1a"]), 6)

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

        # Dotfiles and ./ / backslash / traversal normalization must never strip the leading dot.
        for path, expected in (
            (".github/workflows/test.yml", ".github/workflows/test.yml"),
            ("./.github/workflows/nightly.yml", ".github/workflows/nightly.yml"),
            ("././.github/workflows/test.yml", ".github/workflows/test.yml"),
            (".\\.github\\workflows\\test.yml", ".github/workflows/test.yml"),
            ("/./.github/workflows/test.yml", ".github/workflows/test.yml"),
            ("./core/kernel.disp", "core/kernel.disp"),
            ("scripts/ci_affected.py", "scripts/ci_affected.py"),
            ("lib/../core/kernel.disp", "core/kernel.disp"),
            ("../escape.disp", "../escape.disp"),
        ):
            with self.subTest(path=path):
                res = classify_diff_paths([path])
                self.assertEqual(res["tier1a"], [expected])
                self.assertTrue(res["blocked"])
                self.assertTrue(res["human_merge_required"])

        r_gi = classify_diff_paths([".gitignore"])
        self.assertEqual(r_gi["tier1a"], [])
        self.assertEqual(r_gi["tier1b"], [])
        self.assertEqual(r_gi["tier2_3"], [".gitignore"])
        self.assertFalse(r_gi["blocked"])
        self.assertFalse(r_gi["human_merge_required"])

        r_gi_w = classify_diff_paths(["./.gitignore"], from_worker=True)
        self.assertEqual(r_gi_w["tier2_3"], [".gitignore"])
        self.assertEqual(r_gi_w["worker_disallowed"], [".gitignore"])
        self.assertTrue(r_gi_w["blocked"])

        r_empty = classify_diff_paths(["", "   ", "./", ".", "/"])
        self.assertEqual(r_empty["tier1a"], [])
        self.assertEqual(r_empty["tier2_3"], [])
        self.assertFalse(r_empty["blocked"])

        # Gate/CI-executed scripts, bare protected dir names, quoted paths, and control chars fail closed.
        for path in (
            "scripts/test-compiler-key.sh",
            "scripts/compiler-inputs.awk",
            "scripts/web-compiler.disp",
            "scripts/test-native-cases.py",
            "core",
            "scripts",
            "boot",
            "test",
            ".github/workflows",
            '"core/caf\\303\\251.disp"',
            ' "core/a.disp"',
            "core/café.disp",
            "lib/foo\nbar.disp",
        ):
            with self.subTest(hardened_path=path):
                res = classify_diff_paths([path])
                self.assertTrue(res["blocked"])
                self.assertTrue(res["human_merge_required"])
                self.assertEqual(len(res["tier1a"]), 1)

    def test_collect_diff_paths_catches_renames_non_ascii_and_errors(self) -> None:
        with tempfile.TemporaryDirectory(prefix="disp-rsi-diff-") as td:
            repo = Path(td)
            git = lambda *args: subprocess.run(
                ["git", *args], cwd=repo, check=True, capture_output=True, text=True
            )
            git("init")
            git("config", "user.email", "test@example.com")
            git("config", "user.name", "Test")
            (repo / "core").mkdir()
            (repo / "lib").mkdir()
            (repo / "core" / "min_kernel.disp").write_text("x := t\n", encoding="utf-8")
            git("add", ".")
            git("commit", "-m", "base")
            base_sha = git("rev-parse", "HEAD").stdout.strip()

            # 1. Pure rename out of core/ into lib/ must still report core/min_kernel.disp!
            git("mv", "core/min_kernel.disp", "lib/moved_kernel.disp")
            git("commit", "-m", "rename core file")
            paths, err, _ = collect_diff_paths(repo, base_sha)
            self.assertEqual(err, "")
            self.assertIsNotNone(paths)
            assert paths is not None
            self.assertIn("core/min_kernel.disp", paths)
            self.assertIn("lib/moved_kernel.disp", paths)
            cls = classify_diff_paths(paths)
            self.assertTrue(cls["blocked"])
            self.assertEqual(cls["tier1a"], ["core/min_kernel.disp"])

            # 2. Non-ASCII filename under core/ must not be quoted by git core.quotePath!
            (repo / "core" / "café.disp").write_text("y := t\n", encoding="utf-8")
            git("add", "core/café.disp")
            git("commit", "-m", "non-ascii core file")
            paths2, err2, _ = collect_diff_paths(repo, "HEAD~1")
            self.assertEqual(err2, "")
            self.assertEqual(paths2, ["core/café.disp"])
            cls2 = classify_diff_paths(paths2 or [])
            self.assertTrue(cls2["blocked"])
            self.assertEqual(cls2["tier1a"], ["core/café.disp"])

            # 3. Bad git ref fails closed instead of silently returning [].
            bad_paths, bad_err, _ = collect_diff_paths(repo, "nonexistent-ref-xyz")
            self.assertIsNone(bad_paths)
            self.assertIn("git_diff_failed", bad_err)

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

    def test_watchdog_hub_blackboard_sync_snapshots_absent_present_and_malformed(self) -> None:
        import datetime as dt
        import hashlib
        from rsi.blackboard import post_record
        from rsi.hub import HubState

        now_dt = dt.datetime(2026, 7, 1, 12, 0, 0, tzinfo=dt.timezone.utc)

        # 1. Absent state dir -> gracefully returns None without creating hub files or crashing.
        with tempfile.TemporaryDirectory(prefix="disp-rsi-wd-absent-") as td:
            state = Path(td) / "state"
            state.mkdir()
            self.assertIsNone(collect_hub_snapshot(state, now=now_dt))
            self.assertIsNone(collect_blackboard_snapshot(state, now=now_dt))
            self.assertIsNone(collect_hub_sync_snapshot(state / "hub_sync_status.json", now=now_dt))

            cfg = {"state_dir": str(state), "workers": [], "prune_mod_cache": False}
            res = run_once(cfg, dry_run=True)
            self.assertFalse(res["skipped"])
            summary = read_json(state / "dashboard-summary.json")
            self.assertIsNone(summary["hub"])
            self.assertIsNone(summary["blackboard"])
            self.assertIsNone(summary["hub_sync"])
            self.assertNotIn("hub", make_history_point("2026-07-01T12:00:00Z", {}, [], {}, {}))

        # 2. Present hub, blackboard, and hub_sync_status -> compact summary & history counters populated.
        with tempfile.TemporaryDirectory(prefix="disp-rsi-wd-present-") as td:
            base = Path(td)
            state = base / "state"
            hub_dir = base / "hub"
            bb_dir = base / "bb"

            hub = HubState(hub_dir, clock=lambda: now_dt)
            b1 = b'{"rule": 1}\n'
            s1 = hashlib.sha256(b1).hexdigest()
            hub.put_artifact(s1, b1, kind="wire_rule", producer="w-live")

            hub.enqueue_task({"task_id": "t-done", "kind": "noop_echo", "arch": "any", "priority": 20, "payload": {}})
            hub.enqueue_task({"task_id": "t-run", "kind": "noop_echo", "arch": "any", "priority": 10, "payload": {}})
            hub.enqueue_task({"task_id": "t-q", "kind": "noop_echo", "arch": "any", "priority": 0, "payload": {}})
            leased_done = hub.lease_task({"worker_id": "w-live", "host": "h1", "arch": "aarch64", "cores": 8, "gpu": True})
            self.assertEqual(leased_done["task_id"], "t-done")
            hub.complete_task({"worker_id": "w-live", "task_id": "t-done", "status": "done", "output_artifacts": [s1]})
            leased_run = hub.lease_task({"worker_id": "w-live", "host": "h1", "arch": "aarch64", "cores": 8, "gpu": True})
            self.assertEqual(leased_run["task_id"], "t-run")

            # Inject one stale worker into hub-workers.json.
            w_raw = read_json(hub_dir / "hub-workers.json")
            w_raw["workers"]["w-stale"] = {
                "worker_id": "w-stale",
                "host": "old-node",
                "arch": "x86_64",
                "cores": 4,
                "gpu": False,
                "capabilities": [],
                "last_seen": "2026-07-01T10:00:00Z",
                "active_task_id": None,
                "tasks_done": 3,
                "artifacts_published": 1,
            }
            write_json_atomic(hub_dir / "hub-workers.json", w_raw, hub_dir / "locks/hub_workers_io.lock")

            post_record(bb_dir, kind="claim", author="agent-a", topic="assoc", summary="active claim", ttl_s=600, ts=now_dt)
            post_record(bb_dir, kind="finding", author="agent-b", topic="wire", summary="found rule", artifact_sha=s1, ts=now_dt)

            sync_path = hub_dir / "hub_sync_status.json"
            write_json_atomic(
                sync_path,
                {
                    "schema": 1,
                    "ts": "2026-07-01T11:59:30Z",
                    "totals": {"remotes_total": 2, "remotes_ok": 1, "remotes_error": 1, "cas_pushed": 1, "cas_pulled": 2},
                    "remotes": {
                        "worker-a": {"remote": "worker-a", "ok": True, "last_sync_ts": "2026-07-01T11:59:30Z", "cas": {"pushed": 1, "pulled": 2}},
                        "worker-b": {"remote": "worker-b", "ok": False, "last_sync_ts": "2026-07-01T11:59:30Z", "error": "timeout"},
                    },
                },
                hub_dir / "locks/hub_sync_status.lock",
            )

            hub_snap = collect_hub_snapshot(hub_dir, now=now_dt)
            self.assertIsNotNone(hub_snap)
            self.assertEqual(hub_snap["workers_online"], 1)
            self.assertEqual(hub_snap["workers_stale"], 1)
            self.assertEqual(hub_snap["tasks"]["queued"], 1)
            self.assertEqual(hub_snap["tasks"]["running"], 1)
            self.assertEqual(hub_snap["tasks"]["done"], 1)
            self.assertEqual(hub_snap["cas"]["objects"], 1)
            self.assertEqual(hub_snap["cas"]["total_bytes"], len(b1))

            bb_snap = collect_blackboard_snapshot(bb_dir, now=now_dt)
            self.assertIsNotNone(bb_snap)
            self.assertEqual(bb_snap["total_notes"], 2)
            self.assertEqual(bb_snap["active_claims_count"], 1)
            self.assertEqual(len(bb_snap["recent_notes"]), 2)

            sync_snap = collect_hub_sync_snapshot(sync_path, now=now_dt)
            self.assertIsNotNone(sync_snap)
            self.assertEqual(sync_snap["remotes_ok"], 1)
            self.assertEqual(sync_snap["remotes_error"], 1)
            self.assertFalse(sync_snap["malformed"])

            # Verify history point + view + full watchdog run_once integration with overrides.
            hp = make_history_point(
                "2026-07-01T12:00:00Z",
                {"load_1m": 1.0, "mem_used_gb": 4.0, "mem_total_gb": 16.0, "disk_free_gb": 80.0},
                [],
                {"running": 0, "awaiting_gate": 0, "promoted": 0, "rejected": 0},
                {"enabled": False},
                hub=hub_snap,
                blackboard=bb_snap,
                hub_sync=sync_snap,
            )
            self.assertEqual(hp["hub"]["workers_online"], 1)
            self.assertEqual(hp["hub"]["tasks_queued"], 1)
            self.assertEqual(hp["hub"]["tasks_running"], 1)
            self.assertEqual(hp["hub"]["tasks_done"], 1)
            self.assertEqual(hp["hub"]["cas_objects"], 1)
            self.assertEqual(hp["hub"]["bb_notes"], 2)
            self.assertEqual(hp["hub"]["remotes_ok"], 1)
            self.assertEqual(hp["hub"]["remotes_error"], 1)

            hv = build_history_view([hp])
            self.assertEqual(hv["points"][0]["hub_cas_objects"], 1)
            self.assertEqual(hv["points"][0]["hub_bb_notes"], 2)
            self.assertEqual(hv["points"][0]["hub_remotes_ok"], 1)
            self.assertEqual(hv["points"][0]["hub_remotes_error"], 1)

            cfg = {"state_dir": str(state), "workers": [], "prune_mod_cache": False}
            run_once(cfg, dry_run=False, hub_dir=hub_dir, blackboard_dir=bb_dir, sync_status_path=sync_path)
            summary = read_json(state / "dashboard-summary.json")
            self.assertEqual(summary["hub"]["cas"]["objects"], 1)
            self.assertEqual(summary["blackboard"]["total_notes"], 2)
            self.assertEqual(summary["hub_sync"]["remotes_ok"], 1)
            hist_rows = read_jsonl(state / "telemetry-history.jsonl")
            self.assertEqual(len(hist_rows), 1)
            self.assertEqual(hist_rows[0]["hub"]["cas_objects"], 1)

        # 3. Malformed / corrupt JSON and JSONL files must never crash watchdog.
        with tempfile.TemporaryDirectory(prefix="disp-rsi-wd-corrupt-") as td:
            state = Path(td) / "state"
            (state / "cas" / "meta" / "aa").mkdir(parents=True)
            (state / "hub-queue.json").write_text("{corrupt json", encoding="utf-8")
            (state / "hub-workers.json").write_text("[]", encoding="utf-8")
            (state / "cas" / "meta" / "aa" / ("a" * 64 + ".json")).write_text("not json", encoding="utf-8")
            (state / "hub_sync_status.json").write_text("{broken", encoding="utf-8")
            (state / "blackboard.jsonl").write_text(
                "{truncated\n"
                + json.dumps({"kind": "invalid_kind", "author": "a", "topic": "t"}) + "\n"
                + json.dumps({"id": "bb-ok", "ts": "2026-07-01T11:55:00Z", "kind": "finding", "author": "a", "topic": "ok", "summary": "still readable"}) + "\n",
                encoding="utf-8",
            )

            hub_bad = collect_hub_snapshot(state, now=now_dt)
            self.assertIsNotNone(hub_bad)
            self.assertIn("hub-queue.json", hub_bad["malformed_files"])
            self.assertIn("hub-workers.json", hub_bad["malformed_files"])

            bb_bad = collect_blackboard_snapshot(state, now=now_dt)
            self.assertIsNotNone(bb_bad)
            self.assertEqual(bb_bad["total_notes"], 1)
            self.assertEqual(bb_bad["malformed_lines"], 2)

            sync_bad = collect_hub_sync_snapshot(state / "hub_sync_status.json", now=now_dt)
            self.assertIsNotNone(sync_bad)
            self.assertTrue(sync_bad["malformed"])
            self.assertFalse(sync_bad["ok"])

            cfg = {"state_dir": str(state), "workers": [], "prune_mod_cache": False}
            res_corrupt = run_once(cfg, dry_run=True)
            self.assertFalse(res_corrupt["skipped"])

    def test_mixed_legacy_and_hub_history_and_watchdog_edge_guards(self) -> None:
        import datetime as dt
        from rsi.blackboard import post_record

        now_dt = dt.datetime(2026, 7, 1, 12, 0, 0, tzinfo=dt.timezone.utc)
        ctrl = {"load_1m": 1.2, "mem_used_gb": 8.0, "mem_total_gb": 32.0, "disk_free_gb": 100.0, "gate_stage": "idle"}
        q = {"running": 1, "awaiting_gate": 0, "promoted": 0, "rejected": 0}
        au = {"enabled": False, "workers_totals": {}, "all_totals": {}}

        # 65 legacy rows (no "hub" key) followed by 1 hub-populated row.
        legacy_rows = [
            make_history_point(f"2026-07-01T{10 + i // 60:02d}:{i % 60:02d}:00Z", ctrl, [], q, au)
            for i in range(65)
        ]
        for row in legacy_rows:
            self.assertNotIn("hub", row)
        hub_row = make_history_point(
            "2026-07-01T12:00:00Z",
            ctrl,
            [],
            q,
            au,
            hub={
                "workers_online": 2,
                "tasks": {"queued": 3, "running": 1, "done": 7, "failed": 0},
                "cas": {"objects": 9, "total_bytes": 4096},
            },
            blackboard={"total_notes": 4},
            hub_sync={"remotes_ok": 2, "remotes_error": 0},
        )
        hv = build_history_view(legacy_rows + [hub_row], max_points=180)
        self.assertEqual(hv["samples"], 66)
        self.assertEqual(hv["shown"], 66)
        for pt in hv["points"][:-1]:
            self.assertIsNone(pt["hub_workers_online"])
            self.assertIsNone(pt["hub_cas_objects"])
            self.assertIsNone(pt["hub_bb_notes"])
            self.assertIsNone(pt["hub_remotes_ok"])
        last = hv["points"][-1]
        self.assertEqual(last["hub_workers_online"], 2)
        self.assertEqual(last["hub_tasks_queued"], 3)
        self.assertEqual(last["hub_tasks_running"], 1)
        self.assertEqual(last["hub_tasks_done"], 7)
        self.assertEqual(last["hub_cas_objects"], 9)
        self.assertEqual(last["hub_bb_notes"], 4)
        self.assertEqual(last["hub_remotes_ok"], 2)
        self.assertEqual(last["hub_remotes_error"], 0)

        with tempfile.TemporaryDirectory(prefix="disp-rsi-wd-edges-") as td:
            state = Path(td) / "state"
            # limit=0 returns empty recent_notes and active_claims lists.
            post_record(state, kind="claim", author="a1", topic="t1", summary="c1", ttl_s=600, ts=now_dt)
            post_record(state, kind="finding", author="a2", topic="t2", summary="f1", ts=now_dt)
            bb0 = collect_blackboard_snapshot(state, now=now_dt, limit=0)
            self.assertIsNotNone(bb0)
            self.assertEqual(bb0["total_notes"], 2)
            self.assertEqual(bb0["active_claims_count"], 1)
            self.assertEqual(bb0["recent_notes"], [])
            self.assertEqual(bb0["active_claims"], [])

            # CAS meta with traversal sha256 and missing size must be rejected without stat() escaping cas/blobs.
            meta_dir = state / "cas" / "meta" / "aa"
            meta_dir.mkdir(parents=True)
            (meta_dir / ("a" * 64 + ".json")).write_text(
                json.dumps({"sha256": "../../etc/passwd", "kind": "receipt"}),
                encoding="utf-8",
            )
            hub_snap = collect_hub_snapshot(state, now=now_dt)
            self.assertIsNotNone(hub_snap)
            self.assertEqual(hub_snap["cas"]["objects"], 0)
            self.assertEqual(hub_snap["cas"]["total_bytes"], 0)
            self.assertIn("cas/meta (1)", hub_snap["malformed_files"])

            # ensure_safe_state_dir blocks ~/.t3/userdata paths in watchdog overrides.
            t3_bad = Path.home() / ".t3" / "userdata" / "rsi-bad"
            with self.assertRaises(ValueError):
                collect_hub_blackboard_sync_snapshots(
                    {"state_dir": str(state)},
                    state_paths(state),
                    hub_dir=t3_bad,
                    now=now_dt,
                )

    def test_checker_proposal_validation_strict(self) -> None:
        base = {
            "schema": 1,
            "proposal_id": "trie-checker-v1",
            "module": "lib/theories/trie_checker_e2e.disp",
            "test_module": "lib/theories/trie_checker_e2e.test.disp",
            "refinement_theorem": "trie_cert_walk_refines",
            "target": "min",
        }
        norm = validate_checker_proposal(base)
        self.assertEqual(norm["pairs"], 5)
        self.assertEqual(norm["min_gain_pct"], 5.0)
        self.assertEqual(norm["max_shift_regression_pct"], 0.0)
        self.assertFalse(norm["compact_witness"])

        bad_cases = [
            {**base, "schema": 2},
            {**base, "proposal_id": "../evil"},
            {**base, "module": "core/min_kernel.disp"},
            {**base, "module": "lib/../core/min_kernel.disp"},
            {**base, "module": "lib/frontend/loader.disp"},
            {**base, "test_module": "lib/theories/trie_checker_e2e.disp"},
            {**base, "refinement_theorem": "1bad-name"},
            {**base, "target": "other"},
            {**base, "benchmark_preset": "arbitrary"},
            {**base, "heldout_cmd": ["sh", "-c", "true"]},
            {**base, "max_shift_regression_pct": 0.1},
            {**base, "min_win_ratio": 0.5},
            {**base, "pairs": 0},
            {**base, "pairs": True},
            {**base, "compact_witness": "yes"},
        ]
        for bad in bad_cases:
            with self.subTest(bad=bad):
                with self.assertRaises(ValueError):
                    validate_checker_proposal(bad)

    def test_checker_verify_proposal_enforces_theorem_and_cold_warm_parity(self) -> None:
        proposal = validate_checker_proposal({
            "schema": 1,
            "proposal_id": "trie-v1",
            "module": "lib/theories/trie_checker_e2e.disp",
            "test_module": "lib/theories/trie_checker_e2e.test.disp",
            "refinement_theorem": "trie_cert_walk_refines",
            "target": "min",
        })
        self.assertTrue(
            theorem_was_verified(
                "verify_ns /wt/lib/theories/trie_checker_e2e.disp trie_cert_walk_refines 1 2 3 4 0 0 full\n",
                proposal["module"],
                proposal["refinement_theorem"],
            )
        )
        # Prefix-spoofed directory name must NOT match lib/theories/...
        self.assertFalse(
            theorem_was_verified(
                "verify_ns fake_lib/theories/trie_checker_e2e.disp trie_cert_walk_refines 1 2 3 4 0 0 full\n",
                proposal["module"],
                proposal["refinement_theorem"],
            )
        )

        with tempfile.TemporaryDirectory(prefix="disp-rsi-chk-") as td:
            wt = Path(td) / "wt"
            (wt / "lib" / "theories").mkdir(parents=True)
            (wt / proposal["module"]).write_text("x := t\n", encoding="utf-8")
            (wt / proposal["test_module"]).write_text("test t = t\n", encoding="utf-8")
            cache_dir = Path(td) / "cache"

            ok_err = (
                "verify_ns lib/theories/trie_checker_e2e.disp trie_has_typed_cell 0 1 2 3 0 0 full\n"
                "verify_ns lib/theories/trie_checker_e2e.disp trie_cert_walk_refines 0 1 2 3 1 0 full\n"
            )
            res_ok = verify_checker_proposal(
                proposal,
                wt=wt,
                incumbent=Path("/bin/true"),
                env={},
                prefix=[],
                run_step_fn=lambda cmd, **kw: (0, "ok", ok_err),
                cache_dir=cache_dir,
            )
            self.assertTrue(res_ok["ok"])
            self.assertEqual(res_ok["checked_decls"], 2)

            # Missing theorem (e.g., raw or root-file bypass) must be rejected.
            no_thm_err = "verify_ns lib/theories/trie_checker_e2e.disp other_decl 0 1 2 3 0 0 full\n"
            res_missing = verify_checker_proposal(
                proposal,
                wt=wt,
                incumbent=Path("/bin/true"),
                env={},
                prefix=[],
                run_step_fn=lambda cmd, **kw: (0, "ok", no_thm_err),
                cache_dir=cache_dir,
            )
            self.assertFalse(res_missing["ok"])
            self.assertIn("refinement_theorem_not_verified", res_missing["reason"])

            # Cold vs warm checked-decl count mismatch must be rejected.
            calls = {"n": 0}

            def mismatch_runner(cmd, **kw):
                calls["n"] += 1
                if calls["n"] == 1:
                    return 0, "ok", ok_err
                return 0, "ok", "verify_ns lib/theories/trie_checker_e2e.disp trie_cert_walk_refines 0 1 2 3 1 0 full\n"

            res_mm = verify_checker_proposal(
                proposal,
                wt=wt,
                incumbent=Path("/bin/true"),
                env={},
                prefix=[],
                run_step_fn=mismatch_runner,
                cache_dir=cache_dir,
            )
            self.assertFalse(res_mm["ok"])
            self.assertIn("checker_decl_count_mismatch", res_mm["reason"])

    def test_checker_ab_ba_scoring_and_strict_zero_shift_gate(self) -> None:
        good_heldout = [
            {"order": "AB", "baseline_ms": 100.0, "candidate_ms": 80.0},
            {"order": "BA", "baseline_ms": 100.0, "candidate_ms": 82.0},
            {"order": "AB", "baseline_ms": 100.0, "candidate_ms": 85.0},
            {"order": "BA", "baseline_ms": 100.0, "candidate_ms": 84.0},
            {"order": "AB", "baseline_ms": 100.0, "candidate_ms": 101.0},
        ]
        exact_zero_shift = [
            {"order": "AB", "baseline_ms": 50.0, "candidate_ms": 50.0},
            {"order": "BA", "baseline_ms": 50.0, "candidate_ms": 50.0},
        ]
        res = score_checker_benchmarks(
            heldout_pairs=good_heldout,
            shift_pairs=exact_zero_shift,
            min_gain_pct=5.0,
            min_win_ratio=0.8,
            max_shift_regression_pct=0.0,
            verify_cost_s=1.6,
        )
        self.assertTrue(res["ok"])
        self.assertEqual(res["heldout"]["wins"], 4)
        self.assertAlmostEqual(res["heldout"]["median_gain_pct"], 16.0)
        self.assertAlmostEqual(res["shift"]["median_delta_pct"], 0.0)
        self.assertAlmostEqual(res["payback_runs"], 100.0)

        # Tiny +0.2% unseen-domain shift regression MUST fail the <= 0% shift gate.
        regressed_shift = [
            {"order": "AB", "baseline_ms": 100.0, "candidate_ms": 100.2},
            {"order": "BA", "baseline_ms": 100.0, "candidate_ms": 100.2},
        ]
        res_shift_fail = score_checker_benchmarks(heldout_pairs=good_heldout, shift_pairs=regressed_shift)
        self.assertFalse(res_shift_fail["ok"])
        self.assertIn("unseen_shift_regression", res_shift_fail["reason"])

        # Only 3/5 wins fails win_ratio=0.8 even if median gain >= 5%.
        low_wins = [
            {"order": "AB", "baseline_ms": 100.0, "candidate_ms": 70.0},
            {"order": "BA", "baseline_ms": 100.0, "candidate_ms": 70.0},
            {"order": "AB", "baseline_ms": 100.0, "candidate_ms": 70.0},
            {"order": "BA", "baseline_ms": 100.0, "candidate_ms": 102.0},
            {"order": "AB", "baseline_ms": 100.0, "candidate_ms": 103.0},
        ]
        res_wins_fail = score_checker_benchmarks(heldout_pairs=low_wins, shift_pairs=exact_zero_shift)
        self.assertFalse(res_wins_fail["ok"])
        self.assertIn("heldout_wins_below_threshold", res_wins_fail["reason"])

        # Non-alternating orders rejected.
        with self.assertRaises(ValueError):
            score_checker_benchmarks(
                heldout_pairs=[
                    {"order": "AB", "baseline_ms": 100.0, "candidate_ms": 80.0},
                    {"order": "AB", "baseline_ms": 100.0, "candidate_ms": 80.0},
                ],
                shift_pairs=exact_zero_shift,
            )

    def test_checker_witness_compaction_parse_and_tamper_guard(self) -> None:
        sample_out = (
            "min_witness exported: hop1=deadbeef01234567... hop2=89abcdef01234567... "
            "(5533 unique nodes, 412 shared bindings, 81 trace steps)\n"
        )
        parsed = parse_witness_export_output(sample_out)
        self.assertEqual(
            parsed,
            {
                "target": "min",
                "hop1_prefix": "deadbeef01234567",
                "hop2_prefix": "89abcdef01234567",
                "unique_nodes": 5533,
                "shared_bindings": 412,
                "trace_steps": 81,
            },
        )
        self.assertIsNone(parse_witness_export_output("unrelated output"))

        proposal_skip = validate_checker_proposal({
            "schema": 1,
            "proposal_id": "trie-v1",
            "module": "lib/theories/trie_checker_e2e.disp",
            "test_module": "lib/theories/trie_checker_e2e.test.disp",
            "refinement_theorem": "trie_cert_walk_refines",
            "target": "min",
            "chain_hops": 2,
            "max_chain_hops": 4,
            "compact_witness": False,
        })
        with tempfile.TemporaryDirectory(prefix="disp-rsi-wit-") as td:
            wt = Path(td) / "wt"
            (wt / "core").mkdir(parents=True)
            skip_res = maybe_compact_witness(
                proposal_skip,
                wt=wt,
                incumbent=Path("/bin/true"),
                env={},
                prefix=[],
                run_step_fn=lambda *a, **kw: (0, sample_out, ""),
            )
            self.assertFalse(skip_res["ran"])
            self.assertTrue(skip_res["ok"])

            proposal_compact = dict(proposal_skip, chain_hops=4)
            # Tampered exporter fails closed.
            (wt / "core" / "export_witness.py").write_text("# tampered\n", encoding="utf-8")
            tamper_res = maybe_compact_witness(
                proposal_compact,
                wt=wt,
                incumbent=Path("/bin/true"),
                env={},
                prefix=[],
                run_step_fn=lambda *a, **kw: (0, sample_out, ""),
            )
            self.assertTrue(tamper_res["ran"])
            self.assertFalse(tamper_res["ok"])
            self.assertEqual(tamper_res["reason"], "export_witness_tampered")

            # Bit-identical exporter succeeds and parses telemetry.
            (wt / "core" / "export_witness.py").write_bytes((ROOT / "core" / "export_witness.py").read_bytes())
            ok_res = maybe_compact_witness(
                proposal_compact,
                wt=wt,
                incumbent=Path("/bin/true"),
                env={},
                prefix=[],
                run_step_fn=lambda *a, **kw: (0, sample_out, ""),
            )
            self.assertTrue(ok_res["ran"])
            self.assertTrue(ok_res["ok"])
            self.assertEqual(ok_res["summary"]["trace_steps"], 81)

    def test_gate_checker_profile_requires_valid_manifest(self) -> None:
        with tempfile.TemporaryDirectory(prefix="disp-rsi-gate-chk-") as td:
            state = Path(td) / "state"
            cfg = {"state_dir": str(state)}
            res = run_gate(
                cfg,
                run_id="chk-missing",
                branch="HEAD",
                profile="checker",
                from_worker=False,
                verify_targets=[],
                dry_run_main=True,
                use_sandbox=False,
                base_ref="HEAD",
                checker_proposal=None,
            )
            self.assertEqual(res["status"], "rejected")
            self.assertEqual(res["reject_reason"], "missing_checker_proposal")

    def test_run_checker_benchmark_targets_isolated_worktree(self) -> None:
        proposal = validate_checker_proposal({
            "schema": 1,
            "proposal_id": "trie-v1",
            "module": "lib/theories/trie_checker_e2e.disp",
            "test_module": "lib/theories/trie_checker_e2e.test.disp",
            "refinement_theorem": "trie_cert_walk_refines",
            "target": "min",
            "benchmark_preset": "layer2_trie_scale",
            "pairs": 2,
        })
        seen: dict[str, object] = {}
        fake_json = json.dumps({
            "heldout_pairs": [
                {"order": "AB", "baseline_ms": 100.0, "candidate_ms": 80.0},
                {"order": "BA", "baseline_ms": 100.0, "candidate_ms": 82.0},
            ],
            "shift_pairs": [
                {"order": "AB", "baseline_ms": 50.0, "candidate_ms": 48.0},
                {"order": "BA", "baseline_ms": 50.0, "candidate_ms": 49.0},
            ],
        })

        def fake_runner(cmd, **kw):
            seen["cmd"] = list(cmd)
            seen["cwd"] = kw.get("cwd")
            return 0, fake_json, ""

        wt = Path("/tmp/isolated-candidate-wt")
        res = run_checker_benchmark(
            proposal,
            wt=wt,
            incumbent=Path("/bin/true"),
            env={},
            prefix=[],
            run_step_fn=fake_runner,
            verify_cost_s=2.0,
        )
        self.assertTrue(res["ok"])
        cmd = seen["cmd"]
        self.assertIsInstance(cmd, list)
        root_idx = cmd.index("--root")
        self.assertEqual(cmd[root_idx + 1], str(wt))
        self.assertEqual(seen["cwd"], wt)


if __name__ == "__main__":
    unittest.main()
