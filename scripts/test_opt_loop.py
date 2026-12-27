#!/usr/bin/env python
"""Hermetic unit tests for `scripts/opt-loop.py` and `lib/search/opt_loop.disp` CLI."""

from __future__ import annotations

import importlib.util
import json
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]


def _load_opt_loop():
    spec = importlib.util.spec_from_file_location("_disp_opt_loop", ROOT / "scripts/opt-loop.py")
    assert spec is not None and spec.loader is not None
    mod = importlib.util.module_from_spec(spec)
    spec.loader.exec_module(mod)
    return mod


opt_loop = _load_opt_loop()


class TestOptLoopHelpers(unittest.TestCase):
    def test_extract_disp_blocks(self) -> None:
        raw = "<think>drafting</think>\nHere you go:\n```disp\nlet cand_new := {x} => x\nlet cand_proof := {x} => t\n```\n"
        blocks = opt_loop.extract_disp_blocks(raw)
        self.assertEqual(len(blocks), 1)
        self.assertIn("cand_new", blocks[0])
        self.assertNotIn("<think>", blocks[0])
        self.assertEqual(opt_loop.extract_disp_blocks("let cand_new := t"), ["let cand_new := t"])

    def test_collect_inbox_candidates_batching(self) -> None:
        with tempfile.TemporaryDirectory(prefix="opt-loop-inbox-") as td:
            tdir = Path(td) / "List.enumerate"
            tdir.mkdir()
            (tdir / "r1.disp").write_text("let cand_new := a\nlet cand_proof := t\n", encoding="utf-8")
            (tdir / "r2.disp").write_text("let cand_new := b\nlet cand_proof := t\n", encoding="utf-8")
            seen: set[str] = set()
            first = opt_loop.collect_inbox_candidates(Path(td), "List.enumerate", seen, max_batch=1)
            self.assertEqual([n for n, _ in first], ["r1.disp"])
            all_items = opt_loop.collect_inbox_candidates(Path(td), "List.enumerate", seen, max_batch=0)
            self.assertEqual([n for n, _ in all_items], ["r1.disp", "r2.disp"])

    def test_write_target_spec_preserves_eight_lines(self) -> None:
        targets = json.loads((ROOT / "bench/opt-targets.json").read_text(encoding="utf-8"))["targets"]
        self.assertGreaterEqual(len(targets), 10)
        with tempfile.TemporaryDirectory(prefix="opt-loop-test-") as td:
            for t in targets:
                p = Path(td) / f"{opt_loop.safe_name(t['name'])}.tsv"
                opt_loop.write_target_spec(p, t)
                lines = p.read_text(encoding="utf-8").splitlines()
                self.assertEqual(len(lines), 8, f"spec line count mismatch for {t['name']}")

    def test_disp_cli_check_pure_and_pick(self) -> None:
        local = ROOT / ".disp-cache/native/disp"
        bin_native = ROOT / "bin/disp-native"
        disp = local if local.is_file() else (bin_native if bin_native.is_file() else None)
        if disp is None:
            self.skipTest("native disp binary not built")
        with tempfile.TemporaryDirectory(prefix="opt-loop-cli-") as td:
            root_td = Path(td)
            cache = ROOT / ".disp-cache/mod-v1"
            good = root_td / "good.disp"
            good.write_text(
                "let cand_new := {xs} => triage([], {_} => [], {h, tl} => cons(h, tl), xs)\n"
                "let cand_proof := {xs} => if (xs.is_nil) { t } else { t }\n",
                encoding="utf-8",
            )
            bad = root_td / "bad.disp"
            bad.write_text(
                'open use "lib/io.disp"\nlet cand_new := IO.read_file\nlet cand_proof := t\n',
                encoding="utf-8",
            )
            rg = opt_loop.run_disp_cmd(
                disp,
                ["run", "--raw", "--allow-all-io", str(opt_loop.OPT_LOOP_DISP), "--", "check-pure", str(good), "500"],
                mod_cache_dir=cache,
                timeout_s=30,
            )
            self.assertEqual(rg.returncode, 0, rg.stderr)
            self.assertTrue(rg.stdout.startswith("OK\t"), rg.stdout)

            rb = opt_loop.run_disp_cmd(
                disp,
                ["run", "--raw", "--allow-all-io", str(opt_loop.OPT_LOOP_DISP), "--", "check-pure", str(bad), "500"],
                mod_cache_dir=cache,
                timeout_s=30,
            )
            self.assertNotEqual(rb.returncode, 0)
            self.assertIn("REJECT\t", rb.stdout)

            stats = {
                "Slow.fn": {"cur_steps": 100, "base_steps": 100, "avg_verify_ms": 5000, "misses": 3, "weight": 1},
                "Hot.fn": {"cur_steps": 1500, "base_steps": 1500, "avg_verify_ms": 400, "misses": 0, "weight": 4},
            }
            chosen = opt_loop.pick_target_via_disp(disp, stats, root_td, cache)
            self.assertEqual(chosen, "Hot.fn")


if __name__ == "__main__":
    unittest.main()
