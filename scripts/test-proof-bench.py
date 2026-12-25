#!/usr/bin/env python
"""Regression tests for the ordered verification protocol and edit metrics."""

from pathlib import Path
import tempfile
import unittest
from unittest.mock import patch

import perf
from proof_bench import VerifySession, profile_request


class VerificationTests(unittest.TestCase):
    def compiler(self, program):
        temp = tempfile.TemporaryDirectory()
        self.addCleanup(temp.cleanup)
        path = Path(temp.name) / "fixture"
        path.write_text("#!/usr/bin/env python\nimport sys\n" + program)
        path.chmod(0o700)
        return path

    def test_stream_boundaries_and_recovery(self):
        compiler = self.compiler("""
for i, line in enumerate(sys.stdin, 1):
    path = line.rstrip()
    verdict = "FAIL" if i == 2 else "PASS"
    print(f"verify_ns {path} d{i} 0 1000000 3000000 3000000 0 0 full", file=sys.stderr)
    print(f"verify_reuse {path} {i} {i-1} 1 {i-1}", file=sys.stderr)
    print(f"RESULT {i} {verdict} 0 0 {path}", flush=True)
sys.exit(1)
""")
        with VerifySession(compiler) as session:
            for i in range(1, 4):
                r = profile_request(session, "path with spaces.disp")
                self.assertEqual(r["ok"], i != 2)
                self.assertEqual(r["target_decls"], 1)
                self.assertEqual(r["check_ms"], 2)
                self.assertEqual(r["reuse"], dict(total=i, reused=i-1, checked=1, prefix=i-1))
                self.assertEqual(r["slowest"]["decl"], f"path with spaces.disp:d{i}")
        self.assertGreater(session.peak_rss_mb, 0)

    def test_broken_protocol(self):
        for out in ("RESULT 1 PASS 0 0 other", "RESULT 2 PASS 0 0 root", "RESULT 1 PASS 0 1 root", ""):
            with self.subTest(out=out), self.assertRaises(RuntimeError):
                with VerifySession(self.compiler(f"input()\nprint({out!r})")) as session:
                    session.request("root")

    def test_expired_and_killed_are_distinct(self):
        for code, error in [(124, TimeoutError), (137, RuntimeError)]:
            with self.subTest(code=code), self.assertRaises(error):
                with VerifySession(self.compiler(f"input()\nsys.exit({code})")) as session:
                    session.request("root")

    def test_rejected_path_does_not_advance_session(self):
        with VerifySession(self.compiler('print("RESULT 1 PASS 0 0", input())')) as session:
            for name in ("", "a\nb", "a\rb"):
                with self.assertRaises(ValueError):
                    session.request(name)
            self.assertTrue(session.request("valid")["ok"])

    def test_old_profiles_and_aggregate(self):
        self.assertNotIn("reuse", perf.parse_stderr_telemetry([]))
        result = perf.parse_stderr_telemetry(["verify_reuse a b 8 5 3 4", "verify_reuse c 2 2 0 2"])
        self.assertEqual(result["reuse"], dict(total=10, reused=7, checked=3, prefix=6))

    def test_perf_uses_edit_latency(self):
        with patch.object(perf, "make_base_record", return_value={}), patch.object(
            perf, "run_measured", return_value=(0, ["{}"], [], {"ok": True})
        ):
            record = perf.run_workload("warm_file_edit", perf.WORKLOADS["warm_file_edit"], disp=Path("disp"),
                                       label=None, preset="edits", mem_max="1G", swap_max="0",
                                       timeout_override=None, cache_dir=None, view_names=[])
            self.assertFalse(record["ok"])
        self.assertEqual(perf.comparison_seconds(dict(wall_s=10, proof_edit=dict(median_s=.5))), .5)
        self.assertEqual(perf.comparison_seconds(dict(wall_s=10)), 10)

    def test_comparison_settings(self):
        a = dict(wall_s=10, mod_cache=True, proof_warm=dict(policy="full", mean_single_proof_s=.4))
        self.assertEqual(perf.comparison_seconds(a), .4)
        self.assertTrue(perf.comparable(a, a))
        self.assertFalse(perf.comparable(a, dict(a, mod_cache=False)))
        self.assertFalse(perf.comparable(a, dict(a, proof_warm=dict(policy="direct"))))

    def test_summary_requires_complete_samples(self):
        edit = dict(wall_s=.25, target_decls=1, reuse=None)
        data = dict(ok=True, median_s=.25, policy="default",
                    modules={"a": dict(median_s=.25, edits=[edit], unchanged=edit, initial=edit)})
        self.assertEqual(perf.proof_summary("proof_edit", data)["modules"]["a"]["checked"], [1])
        for invalid in (None, [], dict(data, ok=False), dict(data, modules={}),
                        dict(data, median_s=float("nan")), dict(data, median_s=0)):
            with self.assertRaises(ValueError):
                perf.proof_summary("proof_edit", invalid)
        for sample in (dict(edit, wall_s=float("inf")), dict(edit, target_decls=0)):
            data["modules"]["a"]["edits"] = [sample]
            with self.assertRaises(ValueError):
                perf.proof_summary("proof_edit", data)

    def test_expired_request_stops_before_reading_more_output(self):
        session = VerifySession(Path("disp"))
        with patch("proof_bench.select.select") as ready:
            with self.assertRaises(TimeoutError):
                session._read(0)
            ready.assert_not_called()


if __name__ == "__main__":
    unittest.main()
