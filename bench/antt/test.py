"""Corpus invariants, profile format regressions and a small native parity check."""

import json
import os
import re
import subprocess
import sys
import unittest
from pathlib import Path

from compare import CORE_MATH, antt_profile
from corpus import HERE, PRELUDE, numeral, revisions
from run import ROOT, check_parity, record


class Corpus(unittest.TestCase):
    def test_numerals(self):
        self.assertEqual(numeral(100, False, CORE_MATH), "(mul n10 n10)")
        self.assertEqual(numeral(100, True), "c_mul(c_ten_alt, c_ten_alt)")
        for n in (1, 2, 5, 15, 21, 100, 1000, 1000000):
            for alternate in (False, True):
                term = numeral(n, alternate, CORE_MATH)
                self.assertEqual(term.count("("), term.count(")"))
            self.assertNotEqual(numeral(n, False, CORE_MATH), numeral(n, True, CORE_MATH))

    def test_width_and_edits(self):
        for n in (1, 3, 16, 64, 256, 1024):
            variants = revisions(f"fan:{n}")
            base = variants["base"]
            self.assertEqual(base.members, ["fan_add", *(f"step{i}" for i in range(n)), "join"])
            self.assertEqual(len({r.source for r in variants.values()}), 9)
            self.assertEqual(len(variants["append"].members), n + 3)
            self.assertTrue(variants["append"].source.startswith(base.source))
            for edit in ("leaf", "join", "shared", "bad-leaf", "bad-join", "bad-shared"):
                lines = zip(base.source.splitlines(), variants[edit].source.splitlines(), strict=True)
                self.assertEqual(sum(a != b for a, b in lines), 1)
            for rev in variants.values():
                self.assertEqual(re.findall(r"Eq\(step(\d+)\(", rev.source), [str(i) for i in range(n)])

    def test_laws_and_conversions(self):
        for case, size in (("nat", 16), ("list", 42), ("copies:2", 84),
                           ("natconv:100", 21), ("treeconv:5", 21), ("forcetree:5", 20)):
            base, bad = revisions(case).values()
            self.assertEqual(len(base.members), size)
            self.assertEqual(len(set(base.members)), size)
            self.assertEqual(base.members, bad.members)
            self.assertEqual(base.members[-1], bad.reject)
            self.assertNotEqual(base.source, bad.source)
            self.assertEqual(base.source.count(PRELUDE), 1)
        for case in ("fan:0", "copies:-1", "treeconv", "nat:2"):
            with self.assertRaises(ValueError):
                revisions(case)

    def test_independent_copies(self):
        first = revisions("list")["base"]
        rest = revisions("copies:3")["base"].source.removeprefix(first.source)
        # Every local reference in the renamed sections must point into the same copy.
        for i in (1, 2):
            expected = re.sub(r"\b([nl]_\w+)\b", rf"\1_c{i}", first.source.removeprefix(PRELUDE))
            self.assertTrue(rest.startswith(expected))
            rest = rest.removeprefix(expected)
        self.assertFalse(rest)


class Profiles(unittest.TestCase):
    path = Path("/tmp/source with spaces/root.test.disp")

    def test_upstream_reads(self):
        tsv = ("name\tmicros\tsteps\tinterface_reads\tbody_reads\n"
               "Nat\t4\t2\t0\t0\nadd\t1\t3\t1\t0\nstep0\t2\t4\t2\t1\nall\t5\t10\t3\t2\n")
        summary = "test: 1.0 ms wall — prepared in 0.6 ms; checked in 0.4 ms by 1 thread(s)"
        result = antt_profile("fan:1", tsv, summary)
        self.assertEqual((result["steps"], result["members"], result["body_reads"]["all"]), (19, 4, 2))
        self.assertEqual(result["target"]["check_ms"], 0.005)
        for data, err in ((tsv, ""), (tsv[:-2] + "1\n", summary), (tsv, summary.replace("1 thread", "2 thread"))):
            with self.assertRaises(ValueError):
                antt_profile("fan:1", data, err)

    def sample(self, edit, lines, rc=0):
        result = {"ok": rc == 0, "lines": lines, "rc": rc, "peak_rss_mb": 1, "wall_ns": 10}
        return record("fan:3", edit, revisions("fan:3")[edit], self.path, result)

    def test_verify_reuse(self):
        p = self.path
        lines = [
            "verify_ns imported.disp extra 1 2 3 4 10 0 full",
            f"verify_ns {p} step1 1 2 3 4 1 0 direct",
            f"verify_ns {p} join 5 6 7 8 3 0 direct",
            f"verify_edges_ns {p} 9 10 0",
        ]
        reuse = f"verify_reuse {p} 5 3 2 2"
        row = self.sample("leaf", [*lines, reuse])
        self.assertTrue(row["ok"], row)
        self.assertEqual(row["deps"], {"step1": 1, "join": 3})
        self.assertEqual(row["reuse"], {"total": 5, "reused": 3, "checked": 2, "prefix": 2})
        self.assertFalse(self.sample("leaf", lines)["ok"])
        self.assertFalse(self.sample("leaf", [*lines, reuse, reuse])["ok"])
        self.assertFalse(self.sample("leaf", [*lines, f"verify_reuse {p} 5 2 3 2"])["ok"])
        lines[2] = f"verify_ns {p} join 5 6 7 8 1 0 direct"
        self.assertFalse(self.sample("leaf", [*lines, reuse])["ok"])

    def test_unrelated_failures_do_not_count_as_rejections(self):
        fail = f"FAIL {self.path}: kernel verification failed: "
        self.assertTrue(self.sample("bad-leaf", [fail + "step1"], 1)["ok"])
        self.assertFalse(self.sample("bad-leaf", [fail + "step10"], 1)["ok"])
        self.assertFalse(self.sample("bad-leaf", ["parse error"], 1)["ok"])
        self.assertEqual(self.sample("bad-leaf", ["disp: evaluator stack limit"], 1)["verdict"], "stack_limit")
        for code, verdict in ((124, "timeout"), (137, "killed")):
            row = self.sample("bad-leaf", [fail + "step1"], code)
            self.assertEqual(row["verdict"], verdict)
            self.assertFalse(row["ok"])

    def test_parity_with_partial_profiles(self):
        fail = f"FAIL {self.path}: kernel verification failed: step0, step1, step2"
        warm = self.sample("bad-shared", [fail], 1)
        fresh = self.sample("bad-shared", [f"verify_ns {self.path} fan_add 1 2 3 4 0 0 full", fail], 1)
        incomplete = self.sample("bad-shared", [fail.split(",")[0]], 1)
        self.assertTrue(all(row["ok"] for row in (warm, fresh, incomplete)))
        for first, second in ((warm, fresh), (fresh, warm)):
            seen = {}
            self.assertIsNone(check_parity(seen, first))
            self.assertIsNone(check_parity(seen, second))
            self.assertIn("diagnostic", check_parity(seen, incomplete))
            changed = dict(fresh, deps={"fan_add": 1})
            self.assertIn("fan_add", check_parity(seen, changed))
            self.assertIsNone(check_parity(seen, dict(changed, source_sha256="other")))


class Smoke(unittest.TestCase):
    def test_fresh_and_warm(self):
        cmd = [sys.executable, "-B", str(HERE / "run.py"), "--case", "fan:4",
               "--root", os.environ.get("DISP_ROOT", str(ROOT)),
               "--mode", "cached", "--mode", "warm", "--fresh-edits"]
        result = subprocess.run(cmd, capture_output=True, text=True, check=False)
        rows = [json.loads(line) for line in result.stdout.splitlines()]
        self.assertEqual(result.returncode, 0, (result.stderr, [r for r in rows if not r["ok"]]))
        fresh = {r["edit"]: r for r in rows if r["mode"] == "cached"}
        warm = {r["edit"]: r for r in rows if r["mode"] == "warm"}
        self.assertEqual((len(fresh), len(warm), len(rows)), (9, 18, 27))
        self.assertEqual((fresh["base"]["checked"], fresh["base"]["checked_deps"]), (6, 8))
        for edit, row in warm.items():
            ref = fresh.get(edit, fresh["base"])
            self.assertEqual(row["source_sha256"], ref["source_sha256"])
            self.assertEqual(row["verdict"], "reject" if edit.startswith("bad-") else "accept")
            self.assertEqual(row["verdict"], ref["verdict"])
            self.assertLessEqual(row["deps"].items(), ref["deps"].items())
        if warm["base"]["reuse"] is not None:
            self.assertEqual(warm["unchanged"]["checked"], 0)
            self.assertEqual(warm["append"]["deps"], {"step4": 1})
            self.assertEqual(warm["join"]["deps"], {"join": 4})
            self.assertLessEqual({"step2", "join"}, warm["leaf"]["deps"].keys())
            self.assertEqual(warm["shared"]["checked"], 6)
            for edit in ("append", "leaf", "shared", "join"):
                self.assertEqual(warm[f"restore-bad-{edit}"]["checked"], 0)
        worst = max(warm.values(), key=lambda row: row["wall_s"])
        print(f"Slowest warm request was {worst['edit']} in {worst['wall_s']:.3f}s")


if __name__ == "__main__":
    unittest.main()
