#!/usr/bin/env python
"""Focused unit tests for `archive/experiments/proof-policy/evolve.py`."""

from __future__ import annotations

import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

HERE = Path(__file__).resolve().parent
sys.path.insert(0, str(HERE))
import evolve  # noqa: E402
import proof_bench  # noqa: E402


def _fake_cohort_res(policy: str, cohort: str, wall_s: float, *, ok: bool = True,
                     decls: int = 10, peak_rss_mb: float | None = 128.0) -> dict:
    return {
        "cohort": cohort,
        "policy": policy,
        "ok": ok,
        "error": None if ok else "timeout",
        "wall_s": wall_s,
        "session_wall_s": wall_s,
        "preload_wall_s": 0.0,
        "peak_rss_mb": peak_rss_mb,
        "host_load1": 0.5,
        "decls": decls if ok else 0,
        "target_decls": decls if ok else 0,
        "search_ms": wall_s * 500.0,
        "check_ms": wall_s * 500.0,
        "extra_ms": 0.0,
        "stages": {"full": decls} if ok else {},
        "modules": [
            {
                "path": f"fake/{cohort}.disp",
                "ok": ok,
                "wall_s": wall_s,
                "decls": decls if ok else 0,
                "target_decls": decls if ok else 0,
                "tests_passed": 1 if ok else 0,
                "search_ms": wall_s * 500.0,
                "check_ms": wall_s * 500.0,
                "extra_ms": 0.0,
                "stages": {"full": decls} if ok else {},
            }
        ],
    }


class TestProofPolicyEvolve(unittest.TestCase):
    def test_validate_cohorts_real_and_rejections(self) -> None:
        evolve.validate_cohorts()

        # Relative unnormalized path matching EDIT_POINTS must fail with ValueError.
        bad_edit = {k: list(v) for k, v in evolve.COHORTS.items()}
        bad_edit["fold1"] = ["./lib/eq.disp"]
        with self.assertRaises(ValueError):
            evolve.validate_cohorts(cohorts=bad_edit)

        # Duplicate normalized path across cohorts must fail.
        bad_dup = {k: list(v) for k, v in evolve.COHORTS.items()}
        bad_dup["fold1"] = [f"./{evolve.COHORTS['fold0'][0]}"]
        with self.assertRaises(ValueError):
            evolve.validate_cohorts(cohorts=bad_dup)

        # Missing manifest must fail loudly rather than silently skipping cross-split checks.
        with self.assertRaises(ValueError):
            evolve.validate_cohorts(manifest_path=Path("/nonexistent/rsi-manifest.json"))

        # Cross-split overlap against manifest must fail.
        with tempfile.TemporaryDirectory(prefix="disp-evolve-test-") as td:
            mp = Path(td) / "manifest.json"
            mp.write_text(json.dumps({
                "splits": {
                    "train": {"modules": [evolve.COHORTS["shift"][0]]},
                    "heldout": {"modules": []},
                    "shift": {"modules": []},
                }
            }), encoding="utf-8")
            with self.assertRaises(ValueError):
                evolve.validate_cohorts(manifest_path=mp)

    def test_capped_proof_bench_proxy_and_restore(self) -> None:
        orig_stdlib_run = subprocess.run
        orig_pb_sub = proof_bench.subprocess
        seen_envs: list[dict] = []

        class _FakeSub:
            def run(self, *args, **kwargs):
                seen_envs.append(dict(kwargs.get("env") or {}))
                return "ok"

        with mock.patch.object(proof_bench, "subprocess", _FakeSub()):
            with self.assertRaises(RuntimeError):
                with evolve._capped_proof_bench("1234M", "111M"):
                    # Global stdlib subprocess.run must remain completely untouched.
                    self.assertIs(subprocess.run, orig_stdlib_run)
                    # Calling without env= must still inject both caps.
                    self.assertEqual(proof_bench.subprocess.run(["true"]), "ok")
                    # Calling with explicit env= must inject both caps.
                    self.assertEqual(proof_bench.subprocess.run(["true"], env={"FOO": "1"}), "ok")
                    raise RuntimeError("boom")
            # Proxy must restore proof_bench.subprocess even after exception.
            self.assertNotIsInstance(proof_bench.subprocess, evolve._CappedSubprocessProxy)
        self.assertIs(proof_bench.subprocess, orig_pb_sub)
        self.assertEqual(len(seen_envs), 2)
        for env in seen_envs:
            self.assertEqual(env["DISP_MEM_MAX"], "1234M")
            self.assertEqual(env["DISP_SWAP_MAX"], "111M")
        self.assertEqual(seen_envs[1]["FOO"], "1")

    def test_eval_cohort_capped_preserves_rss_and_scales_timeout(self) -> None:
        seen_session_timeout = []

        class _FakeSess:
            def __init__(self, *args, **kwargs):
                seen_session_timeout.append(kwargs["session_timeout_s"])
                self.peak_rss_mb = 321.5

            def __enter__(self):
                return self

            def __exit__(self, exc_type, exc, tb):
                self.peak_rss_mb = 456.0
                return False

        with (
            mock.patch.object(evolve, "VerifySession", _FakeSess),
            mock.patch.object(evolve, "profile_request", side_effect=RuntimeError("boom")),
        ):
            r = evolve.eval_cohort_capped(
                Path("/fake/disp"), evolve.BASELINE_POLICY, "shift",
                ["a.disp", "b.disp", "c.disp", "d.disp", "e.disp"],
                req_timeout_s=240,
            )
        self.assertFalse(r["ok"])
        self.assertEqual(r["peak_rss_mb"], 456.0)
        self.assertEqual(seen_session_timeout, [240 * 5 + 60])

    def test_run_ab_ba_short_circuits_on_prime_failure(self) -> None:
        calls: list[tuple[str, str]] = []

        def fake_eval(disp, policy, cohort_name, modules, **kwargs):
            calls.append((policy, cohort_name))
            if policy == "bad|auto|default":
                return _fake_cohort_res(policy, cohort_name, 240.0, ok=False, peak_rss_mb=200.0)
            return _fake_cohort_res(policy, cohort_name, 10.0, ok=True, peak_rss_mb=150.0)

        with mock.patch.object(evolve, "eval_cohort_capped", side_effect=fake_eval):
            res = evolve.run_ab_ba(
                Path("/fake/disp"), evolve.BASELINE_POLICY, "bad|auto|default",
                "heldout", ["a.disp"], req_timeout_s=240, mod_cache=True,
            )
        # Champion failed during prime and must NOT be re-run twice in AB/BA.
        self.assertEqual(sum(1 for pol, _ in calls if pol == "bad|auto|default"), 1)
        self.assertTrue(res["base_ok"])
        self.assertFalse(res["champ_ok"])
        self.assertFalse(res["admissibility_ok"])
        self.assertEqual(res["peak_rss_mb"], 200.0)

    def test_measure_bracketed_fails_loudly_on_baseline_timeout(self) -> None:
        call_n = {"n": 0}

        def fake_eval(disp, policy, cohort_name, modules, **kwargs):
            call_n["n"] += 1
            # Gen 0 fold0 & fold1 succeed (calls 1..2 with mod_cache=False),
            # then first bracket baseline fails (call 3).
            if call_n["n"] <= 2:
                return _fake_cohort_res(policy, cohort_name, 10.0, ok=True)
            if policy == evolve.BASELINE_POLICY:
                return _fake_cohort_res(policy, cohort_name, 240.0, ok=False)
            return _fake_cohort_res(policy, cohort_name, 15.0, ok=True)

        with (
            mock.patch.object(evolve, "eval_cohort_capped", side_effect=fake_eval),
            mock.patch.object(evolve, "gen1_candidates", return_value=["cand1"]),
        ):
            with self.assertRaisesRegex(RuntimeError, "Bracket baseline failed admissibility"):
                evolve.run_evolution(Path("/fake/disp"), req_timeout_s=60, mod_cache=False)

    def test_h2h_does_not_dethrone_incumbent_on_incumbent_timeout(self) -> None:
        # Gen 1 promotes cand1 (faster than baseline 10s -> 8s);
        # Gen 2 offers cand2 (appears 7s vs 10s local base), but during H2H
        # incumbent times out (240s, ok=False). cand2 MUST NOT dethrone cand1.
        h2h_seen = {"inc_fail": False}

        def fake_eval(disp, policy, cohort_name, modules, **kwargs):
            if policy == evolve.BASELINE_POLICY:
                return _fake_cohort_res(policy, cohort_name, 10.0, ok=True)
            if policy == "cand1":
                if h2h_seen["inc_fail"]:
                    return _fake_cohort_res(policy, cohort_name, 240.0, ok=False)
                return _fake_cohort_res(policy, cohort_name, 8.0, ok=True)
            if policy == "cand2":
                # After cand2 finishes fold1, the next cand1 eval is H2H.
                if cohort_name == "fold1":
                    h2h_seen["inc_fail"] = True
                return _fake_cohort_res(policy, cohort_name, 7.0, ok=True)
            return _fake_cohort_res(policy, cohort_name, 12.0, ok=True)

        fake_warm = {
            "policy": "x", "ok": True, "wall_s": 2.0, "preload_wall_s": 0.5,
            "mean_single_proof_s": 2.0, "fresh_disk_cache_ok": True,
            "fresh_disk_cache_mean_s": 3.0, "decls": 1, "edits": [],
        }

        with (
            mock.patch.object(evolve, "eval_cohort_capped", side_effect=fake_eval),
            mock.patch.object(evolve, "eval_warm_capped", return_value=fake_warm),
            mock.patch.object(evolve, "gen1_candidates", return_value=["cand1"]),
            mock.patch.object(evolve, "gen2_mutations", return_value=["cand2"]),
            mock.patch.object(evolve, "gen3_mutations", return_value=[]),
        ):
            res = evolve.run_evolution(Path("/fake/disp"), req_timeout_s=60, mod_cache=False)
        self.assertEqual(res["champion_policy"], "cand1")
        gen2_rec = res["generations"][1]["candidates"][0]
        self.assertFalse(gen2_rec["h2h_inc_ok"])
        self.assertTrue(gen2_rec["h2h_cand_ok"])
        self.assertEqual(gen2_rec["decision"], "rolled_back_2fold")

    def test_shift_gate_zero_regression_boundary(self) -> None:
        fake_warm = {
            "policy": "x", "ok": True, "wall_s": 2.0, "preload_wall_s": 0.5,
            "mean_single_proof_s": 2.0, "fresh_disk_cache_ok": True,
            "fresh_disk_cache_mean_s": 3.0, "decls": 1, "edits": [],
        }

        def run_with_shift_champ(shift_champ_s: float) -> dict:
            def fake_eval(disp, policy, cohort_name, modules, **kwargs):
                if policy == evolve.BASELINE_POLICY:
                    return _fake_cohort_res(policy, cohort_name, 10.0, ok=True)
                wall = shift_champ_s if cohort_name == "shift" else 8.0
                return _fake_cohort_res(policy, cohort_name, wall, ok=True)

            with (
                mock.patch.object(evolve, "eval_cohort_capped", side_effect=fake_eval),
                mock.patch.object(evolve, "eval_warm_capped", return_value=fake_warm),
                mock.patch.object(evolve, "gen1_candidates", return_value=["cand_fast"]),
                mock.patch.object(evolve, "gen2_mutations", return_value=[]),
                mock.patch.object(evolve, "gen3_mutations", return_value=[]),
            ):
                return evolve.run_evolution(Path("/fake/disp"), req_timeout_s=60, mod_cache=False)

        # Exact 0% regression on shift (10.0s == 10.0s) passes shift_no_regress and promotes.
        res_eq = run_with_shift_champ(10.0)
        self.assertTrue(res_eq["gates"]["shift_no_regress"])
        self.assertTrue(res_eq["promote"])

        # Even a tiny +0.1% shift regression (10.01s > 10.0s) must block promotion.
        res_reg = run_with_shift_champ(10.01)
        self.assertFalse(res_reg["gates"]["shift_no_regress"])
        self.assertFalse(res_reg["promote"])


if __name__ == "__main__":
    unittest.main()
