"""Fast rejection and rollback checks for the independent generation driver."""
import json
import os
from pathlib import Path
import runpy
import tempfile
import unittest

gen = runpy.run_path(str(Path(__file__).with_name("native-generation.py")))


class GenerationTests(unittest.TestCase):
    def test_only_policy_bit_may_change(self):
        before = bytearray(256)
        before[:6] = b"\x7fELF\x02\x01"
        before[18:20] = b">\x00"
        row = gen["WORD"]
        row.pack_into(before, 128, 3, 0x400040, 16, 1)
        row.pack_into(before, 160, 4, 0x400050, 24, 2)
        changed = before.copy()
        changed[128 + 25] = 1
        audit = gen["audit"]
        names = ["unary", "binary"]
        audit(before, changed, names, "unary")
        for index in (64, 128, 144, 152, 153, 184, 240):
            with self.subTest(offset=index), self.assertRaises(ValueError):
                tampered = changed.copy()
                tampered[index] ^= 1
                audit(before, tampered, names, "unary")
        with self.assertRaises(ValueError):
            audit(before, changed, names, "binary")

    def test_noise_and_incomplete_trials(self):
        passes = gen["passes"]
        self.assertTrue(passes([(100, 90)] * 5))
        for trials in ([], [(100, 90)] * 4, [(100, 99)] * 5, [(100, 80)] * 3 + [(100, 110)] * 2):
            self.assertFalse(passes(trials))

    def test_rejected_proposal_is_remembered_only_for_that_parent(self):
        with tempfile.TemporaryDirectory() as tmp:
            store = Path(tmp)
            report = {"parent": "a" * 64, "proposal": "parse", "heldout": [{"pairs": []}]}
            gen["record_rejection"](store, report, "no reuse")
            path = gen["rejected"](store, report["parent"], "parse")
            self.assertEqual(json.loads(path.read_bytes()), dict(report, reason="no reuse"))
            self.assertFalse(gen["rejected"](store, "b" * 64, "parse").exists())
            self.assertFalse((store / "active").is_symlink())

    def test_corruption_rejected_before_activation_and_rollback(self):
        with tempfile.TemporaryDirectory() as tmp:
            store = Path(tmp)
            source = store / "exe"
            source.write_bytes(b"base")
            parent = gen["publish"](store, source, {"parent": None})
            gen["activate"](store, parent)
            source.write_bytes(b"candidate")
            winner = gen["publish"](store, source, {"parent": parent}, {"trials": 5})
            gen["activate"](store, winner)
            manifest = json.loads((store / "active/manifest.json").read_bytes())
            gen["activate"](store, manifest["parent"])
            self.assertEqual(os.readlink(store / "active"), parent)
            for name in ("disp", "experiment.json", "manifest.json"):
                path = store / winner / name
                expected = path.read_bytes()
                path.chmod(0o600)
                path.write_bytes(expected + b"!")
                with self.assertRaises(ValueError):
                    gen["activate"](store, winner)
                self.assertEqual((store / "active/disp").read_bytes(), b"base")
                path.write_bytes(expected)


if __name__ == "__main__":
    unittest.main()
