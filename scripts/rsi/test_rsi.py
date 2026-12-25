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
from rsi.common import (
    append_jsonl,
    classify_diff_paths,
    ensure_external_path,
    permanent_lock,
    read_jsonl,
    reduce_swarm_runs,
    scan_privacy,
    write_json_atomic,
)
from rsi.dashboard_server import make_handler
from rsi.watchdog import evaluate_circuit_breakers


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


if __name__ == "__main__":
    unittest.main()
