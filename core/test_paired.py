"""Failure cases for the shared Lean and Rocq proof generator."""

import unittest

from core import paired


class PairedTests(unittest.TestCase):
    def test_malformed_terms(self):
        for text in ("", "()", "a b", "(f x", "(f x))"):
            with self.subTest(text=text), self.assertRaises(ValueError):
                paired.parse(text)

    def test_lean_header_not_consumed(self):
        model = " def passed_m (env : Tree) : Tree :=\n  env\n\n"
        with self.assertRaisesRegex(ValueError, "expected passed_m"):
            paired.produce(model, False)

    def test_missing_root(self):
        with self.assertRaisesRegex(ValueError, "missing paired proofs.*passed_m"):
            paired.produce("", False)

    def test_duplicate(self):
        with self.assertRaisesRegex(ValueError, "duplicate Lean declaration: passed_m"):
            paired.produce("def passed_m (env : Tree) : Tree :=\n  env\n\n" * 2, False)

    def test_rocq_header_not_consumed(self):
        module = "Module FlatLift.\n Definition passed_m := TLeaf.\nEnd FlatLift.\n"
        with self.assertRaisesRegex(ValueError, "expected passed_m"):
            paired.rocq_companion(module, {"passed"})

    def test_missing_rocq_model(self):
        with self.assertRaisesRegex(ValueError, "missing Rocq models.*passed_m"):
            paired.rocq_companion("Module FlatLift.\nEnd FlatLift.\n", {"passed"})

    def test_relation_mismatch(self):
        with self.assertRaisesRegex(ValueError, "branches have different relations"):
            paired.proof("example_m", ["env"], "(selT Tree.leaf env Tree.leaf)", {}, True)

    def test_empty_write(self):
        body = "(Tree.fork (pair_fst_m env) (pair_snd_m env))"
        with self.assertRaisesRegex(ValueError, "expected an inline store write"):
            paired.proof("example_m", ["env"], body, {}, False)
