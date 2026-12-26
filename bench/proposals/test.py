#!/usr/bin/env python
"""Offline checks for the proposal sampler and the comparison protocol."""

import hashlib
import re
import tempfile
import unittest
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import patch

import propose
import laws
import rank
import run
import embed_rank
import bench_gpu


class Suggestions(unittest.TestCase):
    def test_transfer_requires_validation_and_a_missed_control(self):
        train = dict(law="sacoasbc", before=120, after=100, feature="f100101001")
        hints = ["f100101001=sacoasbc"]
        approved = laws.approved_law(train, train, hints)
        self.assertEqual(approved, train["law"])
        for row in (dict(train, after=101), dict(train, law="-"), dict(train, law="sacsbsac")):
            self.assertIsNone(laws.approved_law(train, row, []))
            with self.assertRaisesRegex(ValueError, "active hints"):
                laws.approved_law(train, row, hints)
        result = dict(program="p", graph="new", law=train["law"])
        arm = dict(heldout=result, approved=approved)
        control = dict(program="p", graph="p")
        self.assertTrue(laws.transferred(arm, control))
        self.assertFalse(laws.transferred(arm, result))
        self.assertFalse(laws.transferred(dict(arm, approved=None), control))
        self.assertFalse(laws.transferred(dict(arm, approved="sacsbsac"), control))
        with self.assertRaisesRegex(ValueError, "control program"):
            laws.transferred(arm, dict(control, program="other"))

    def test_equation_rankings(self):
        rows = [dict(key=k, left=l, right=r, logp=-i)
                for i, (k, l, r) in enumerate(rank.candidates())]
        self.assertEqual(len({row["key"] for row in rows}), 216)
        choices = laws.orders({"ranking": rows}, 6)
        self.assertEqual(choices["local"], [])
        self.assertEqual(choices["model"], [row["key"] for row in rows[:6]])
        self.assertEqual(choices["structure"][0], "sacoasbc")
        for corrupt in (rows[:-1], [rows[1], *rows[1:]], rows[::-1],
                        [dict(rows[0], right="mislabelled"), *rows[1:]],
                        [dict(rows[0], logp=float("nan")), *rows[1:]]):
            with self.assertRaises(ValueError):
                laws.orders({"ranking": corrupt}, 6)

    def test_prefix_trees(self):
        self.assertEqual(laws.tree([1, 0, 0]), bytes([2, 2, 0, 0, 2, 0, 2, 0, 0]))
        payload, expected = laws.example(2)
        self.assertEqual(payload, laws.tree([2, 1]) + laws.tree([0, 1]) + laws.tree([3]))
        self.assertEqual(expected, laws.tree([2, 1, 0, 2, 1, 1, 2, 1, 0, 0, 3]))
        payload2, reversed_output = laws.example(2, "reverse")
        self.assertEqual(payload2, payload)
        self.assertEqual(reversed_output, laws.tree([1, 2, 1, 1, 2, 0, 1, 2, 3]))
        rows, doubled = laws.example(2, "duplicate")
        self.assertEqual(rows, b"\x02" + laws.tree([0, 1]) + b"\x02" + laws.tree([1, 2]) +
                         b"\0" + laws.tree([0, 1]) + laws.tree([3]))
        self.assertEqual(doubled, laws.tree([1, 1, 2, 2, 0, 0, 3]))

    def test_mixed_order_uses_the_same_budget(self):
        controls = laws.orders(None, 6, mixed=True)
        self.assertNotIn("model", controls)
        self.assertEqual(controls["mixed_structure"][:2], ["sacsasbc", "sacoasbc"])
        for n in (1, 6, 20, 216):
            keys = laws.orders(None, n, mixed=True)["mixed_structure"]
            self.assertEqual(len(set(keys)), n)
        self.assertNotEqual(rank.prompt("frames"), rank.prompt("reverse"))
        for n in (0, 217):
            with self.assertRaises(ValueError):
                laws.orders(None, n)

    def test_beam(self):
        def rank(prefixes):
            return [{c: -1.0 for c in propose.choices(p)} for p in prefixes]

        for n in range(1, 6):
            prompt = f"Suggest {n} distinct policies, one per line. Exclude *O/X.\n"
            result = propose.generate(prompt, rank, 12)
            self.assertEqual(len(set(result)), n)
            self.assertNotIn("*O/X", result)
            for policy in result:
                self.assertRegex(policy, r"^\*[BOIEAL]+/[RXM]+$")
                self.assertEqual(len(policy), len(set(policy)))
        self.assertEqual(propose.request("Suggest one search policy for ..."), (1, ""))
        with self.assertRaises(ValueError):
            propose.generate(prompt, rank, n)
        with self.assertRaises(ValueError):
            propose.request("unrecognized")

    def test_prefix(self):
        self.assertEqual(propose.choices("*"), "BOIEAL")
        self.assertEqual(propose.choices("*BOI"), "EAL/")
        self.assertEqual(propose.choices("*BOIEAL/"), "RXM")
        self.assertEqual(propose.choices("*B/RXM"), "\n")

    def test_gpu_bench_prompts_and_quality_metrics(self):
        prompts = bench_gpu.make_policy_prompts(8)
        self.assertEqual(len(prompts), 8)
        for p in prompts:
            slots, excl = propose.request(p)
            self.assertEqual(slots, 3)
            self.assertTrue(excl.startswith("*"))
        all_keys = [k for k, _, _ in rank.candidates()]
        struct_order = sorted(all_keys, key=laws.structural)
        mixed_struct = laws.interleave(struct_order)
        q_struct = bench_gpu.eval_ordering_quality(
            "structural", {c: struct_order for c in bench_gpu.GROUND_TRUTH}
        )
        self.assertEqual(q_struct["ranks"], {"frames": 1, "reverse": 106, "duplicate": 15})
        self.assertEqual(q_struct["hit_at_6"], 1)
        q_mixed = bench_gpu.eval_ordering_quality(
            "mixed_structural", {c: mixed_struct for c in bench_gpu.GROUND_TRUTH}
        )
        self.assertEqual(q_mixed["hit_at_6"], 3)
        self.assertTrue(hasattr(embed_rank, "mean_pool_normalize"))


class Receipts(unittest.TestCase):
    def put(self, kind, text):
        data = text.encode()
        key = hashlib.sha256(kind.encode() + b":" + data).hexdigest()
        (self.directory / key).write_bytes(data)
        return key

    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.directory = Path(tmp.name)
        self.ids = [str(i) * 64 for i in range(1, 6)]
        a, b, c, d, _ = self.ids
        desc = "parent=- policy=*B/X reason="
        self.rows = [desc, "prior=-", f"training p_err={a}", f"validation raw_len={b}",
                     f"heldout Nat.dist={c} Nat.dbl={d}", "response=local", "selected *B/X"]
        self.detail = self.put("measurements", "\n".join(self.rows) + "\n")
        self.key = self.put("experiment", f"promoted reason= measurements={self.detail}\n{desc}\n{self.detail}\n")
        active = self.put("policy", f"-\n*B/X\n{self.key}\n")
        (self.directory / "active").write_text(active)

    def test_single_cohort(self):
        self.assertEqual(run.receipt(self.directory, self.key)[2]["training"]["p_err"], self.ids[0])
        with self.assertRaises(ValueError):
            run.inputs(self.rows + [self.rows[2]])
        self.rows[3] = f"validation raw_len={self.ids[0]}"
        with self.assertRaises(ValueError):
            run.inputs(self.rows)
        (self.directory / self.detail).write_text("altered")
        with self.assertRaises(ValueError):
            run.receipt(self.directory, self.key)

    def test_stable_policy_ranking(self):
        request = self.put("request", "request")
        source = self.put("response", request + "\n*BO/X\n*E/X\n*B/X\n")
        run.verify_response(self.directory, source, ["*E/X", "*B/X", "*BO/X"])
        for policies in (["*B/X", "*E/X", "*BO/X"], ["*E/X", "*B/X"], ["*E/X", "*B/X", "*O/X"]):
            with self.assertRaisesRegex(ValueError, "evaluated policies"):
                run.verify_response(self.directory, source, policies)

    def race(self, program, repeat=1):
        self.body = self.put("body", "code")
        self.table = self.put("constants", "table")
        view = self.put("view", f"{program}\n2\nBX\n{self.body}\n{self.table}\n")
        out = f"solved raw_nat_add policy=*B/X choices=BX view={view} body={self.body} search_ns=41\n"
        with patch.object(run, "run", return_value=(out * repeat, 43)):
            return run.apply(None, self.directory, run.RACE[:1])

    def test_disjoint_race(self):
        for key in self.ids[:4]:
            with self.assertRaisesRegex(ValueError, "reused race"):
                self.race(key)
        with self.assertRaisesRegex(ValueError, "reused race"):
            self.race(self.ids[-1], repeat=2)
        targets = self.race(self.ids[-1])["targets"]
        self.assertEqual(targets["raw_nat_add"]["constants"], self.table)
        self.assertEqual(targets["raw_nat_add"]["search_ns"], 41)

    def test_body_and_constants(self):
        self.race(self.ids[-1])
        for kind, key in (("body", self.body), ("constants", self.table)):
            with self.subTest(kind=kind):
                (self.directory / key).write_bytes(b"changed")
                with self.assertRaisesRegex(ValueError, re.escape(kind)):
                    run.read_object(self.directory, kind, key)

    def test_heldout_ledger_is_immutable(self):
        pointer = self.directory / "equations"
        pointer.write_text(self.ids[0])

        def change_ledger(*args):
            pointer.write_text(self.ids[1])
            return f"program={self.ids[2]} state={self.ids[1]}", 1

        with patch.object(laws, "run", side_effect=change_ledger):
            with self.assertRaisesRegex(ValueError, "ledger"):
                laws.apply(SimpleNamespace(case="frames"), self.directory, 1)


if __name__ == "__main__":
    unittest.main()
