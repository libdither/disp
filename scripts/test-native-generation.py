"""Fast rejection and rollback checks for the independent generation driver."""
import json
import os
from pathlib import Path
import runpy
import struct
import tempfile
import unittest
from unittest.mock import patch

gen = runpy.run_path(str(Path(__file__).with_name("native-generation.py")))


class GenerationTests(unittest.TestCase):
    def test_proposals_must_match_verified_targets(self):
        with patch("subprocess.run") as run:
            run.return_value.returncode = 0
            run.return_value.stderr = b""
            verified = b"verified lex 1 0\n"
            for label in ("simplify", "accumulate-length", "accumulate-reverse", "x86"):
                proposal = f"proposal lex {label}\n".encode()
                run.return_value.stdout = proposal + verified
                result = gen["build"]("compiler", "candidate", [], ["lex"])
                self.assertEqual(result["proposals"], [f"proposal lex {label}"])
            for wrong in (verified, proposal, proposal * 2 + verified, b"proposal parse x86\n" + verified):
                run.return_value.stdout = wrong
                with self.assertRaisesRegex(ValueError, "missing compiler evidence"):
                    gen["build"]("compiler", "candidate", [], ["lex"])

    def test_only_verified_bytes_can_replace_a_view(self):
        image = bytearray(288)
        image[:6] = b"\x7fELF\x02\x01"
        image[18:20] = b">\x00"
        image[120] = 0xe9
        struct.pack_into("<I", image, 121, 144 - 125)
        image[128:144] = b"ABCDEFGHabcdefgh"
        row = gen["WORD"]
        row.pack_into(image, 192, 3, 0x400080, 16, 0x101)
        row.pack_into(image, 224, 4, 0x400088, 24, 0x10002)
        for name, offset, receipt in (("lex", 128, "verified lex 1 0"), ("print", 136, "verified print 2 1")):
            def audit(after, ref=image[offset:offset + 8], body=b"new", evidence=receipt):
                return gen["audit_code"](image, after, ["lex", "print"], name, ref, body, evidence)

            after = image.copy()
            after[offset:offset + 8] = b"new" + b"\xcc" * 5
            self.assertEqual(audit(after)["length"], 3)
            for index in (0, 128, 135, 136, 143, 160, 192, 216, 225, 275):
                tampered = after.copy()
                tampered[index] ^= 1
                with self.subTest(index=index, name=name), self.assertRaises(ValueError):
                    audit(tampered)
            for kwargs in ({"ref": b"forged"}, {"body": b""}, {"body": b"too large"},
                           {"evidence": ""}, {"evidence": "verified lex 3 4"}):
                with self.assertRaises(ValueError):
                    audit(after, **kwargs)

    def test_incomplete_or_uneconomic_runs_cannot_publish(self):
        pairs = [(100, 90)] * 5
        workloads = [{"workload": w, "pairs": pairs} for w in gen["HELD_OUT"]]
        report = dict(build={}, audit={}, replay={}, checks={}, heldout=workloads, search_ns=199, expected_uses=10)
        gen["validate"](report)
        for key in ("audit", "build", "checks", "replay"):
            with self.assertRaises(ValueError):
                gen["validate"]({k: v for k, v in report.items() if k != key})
        for invalid in (dict(search_ns=200), dict(failure="failed replay"),
                        dict(heldout=workloads[:1]), dict(heldout=workloads[:1] * 2)):
            with self.assertRaises(ValueError):
                gen["validate"](dict(report, **invalid))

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
        self.assertTrue(passes([(100, 95)] * 3 + [(100, 99), (100, 101)]))
        self.assertFalse(passes([(100, 95)] * 2 + [(100, 96)] * 3))
        for trials in ([], [(100, 90)] * 4, [(100, 99)] * 5, [(100, 80)] * 3 + [(100, 110)] * 2):
            self.assertFalse(passes(trials))

    def test_rejected_proposal_is_remembered_only_for_that_parent(self):
        with tempfile.TemporaryDirectory() as tmp:
            store = Path(tmp)
            report = {"parent": "a" * 64, "kind": "memo", "proposal": "parse", "heldout": [{"pairs": []}]}
            gen["record_rejection"](store, report, "no reuse")
            path = gen["rejected"](store, report["parent"], "parse")
            self.assertEqual(json.loads(path.read_bytes()), dict(report, reason="no reuse"))
            self.assertFalse(gen["rejected"](store, "b" * 64, "parse").exists())
            code_key = gen["policy_key"]("x86", "parse")
            self.assertFalse(gen["rejected"](store, "a" * 64, code_key).exists())
            gen["record_rejection"](store, dict(report, kind="x86"), "no speedup")
            self.assertTrue(gen["rejected"](store, "a" * 64, code_key).exists())
            self.assertEqual(json.loads(path.read_bytes())["reason"], "no reuse")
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
