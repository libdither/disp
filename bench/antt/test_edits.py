"""Exercise the Fan edit schedule and strict AnTT response matching without an external server."""

import json
import signal
import unittest
from io import BytesIO
from pathlib import Path
from types import SimpleNamespace
from unittest.mock import patch

from corpus import Revision
from edits import analyze, deadline, exchange, frame, workload


class Workload(unittest.TestCase):
    def test_paired_edits(self):
        # Only the generator's edit points are needed here. The runner checks real bases with AnTT.
        header = "data ℕ : T\nadd : A\nadd = suc ih\n"
        steps = "".join(f"step{i} : P (a) (suc zero) (suc (suc (suc zero)))\nstep{i} = v\n" for i in range(3))
        fields = "".join(f"  s{i} : T step{i}\n  s{i} = ⟨j⟩ step{i}\n" for i in range(3))
        source = header + steps + "all :\n" + fields
        with patch("edits.upstream", return_value=source):
            pair = workload(Path(), "fan:3")
        self.assertEqual(len(pair["antt"]), 17)
        for i, ((name, core), (other, disp)) in enumerate(zip(pair["antt"], pair["disp"], strict=True)):
            self.assertEqual(name, other)
            self.assertEqual(core.reject, "all" if disp.reject == "join" else disp.reject)
            self.assertEqual(core.source == pair["antt"][0][1].source, i % 2 == 0)
        edits = dict(pair["antt"])
        self.assertIn("step1 : (x : ℕ) → P (a) (suc x) (suc (suc (suc x)))", edits["leaf"].source)
        self.assertIn("s1 = λ x. ⟨j⟩ (step1 x)", edits["join"].source)
        self.assertTrue(edits["append"].source.startswith(edits["base"].source))
        for bad in (source.replace("suc ih", "ih"), source.replace("step0 :", "step9 :"), ""):
            with patch("edits.upstream", return_value=bad), self.assertRaises(ValueError):
                workload(Path(), "fan:3")


URI = "file:///tmp/Fan.core.antt"
TEXT = "data ℕ : T\nadd : A\nstep1 : P\nall : T\n"
BAD = {"source": "antt", "severity": 1, "code": "BoundaryMismatch", "message": "in the body of `step1`: mismatch"}


def server(*messages):
    def encode(msg):
        data = json.dumps(dict(jsonrpc="2.0", **msg)).encode()
        return f"Content-Length: {len(data)}\r\n\r\n".encode() + data
    return SimpleNamespace(stdin=BytesIO(), stdout=BytesIO(b"".join(map(encode, messages))))


def publish(*diags, **params):
    return {"method": "textDocument/publishDiagnostics", "params": dict({"uri": URI, "diagnostics": diags}, **params)}


def definition(number, line=3):
    span = {"start": {"line": line, "character": 0}, "end": {"line": line, "character": 3}}
    return {"id": number, "result": [{"uri": URI, "range": span}]}


class Protocol(unittest.TestCase):
    def test_open_reject_restore(self):
        proc = server(publish(), definition(1), publish(BAD, version=2), definition(2, 1), publish(), definition(3))
        base = Revision(TEXT)
        bad = Revision(TEXT.replace("step1 : P", "step1 : Q"), "step1")
        for i, (edit, rev) in enumerate([("base", base), ("bad-leaf", bad), ("restore-bad-leaf", base)], 1):
            row = analyze(proc, URI, i, edit, rev)
            self.assertTrue(row["ok"], row)
            self.assertEqual(row["verdict"], "reject" if i == 2 else "accept")
            self.assertEqual(row["members"], 4)
        sent = proc.stdin.getvalue()
        self.assertEqual(sent.count(b"textDocument/didOpen"), 1)
        self.assertEqual(sent.count(b"textDocument/didChange"), 2)
        self.assertEqual(sent.count(b"textDocument/definition"), 3)
        self.assertFalse(proc.stdout.read())

    def test_reject_only_the_intended_failure(self):
        for diags in ([], [BAD, BAD], [dict(BAD, severity=2)], [dict(BAD, code="Internal")],
                      [dict(BAD, message="in the body of `step10`: mismatch")]):
            proc = server(publish(*diags), definition(2, 1))
            self.assertFalse(analyze(proc, URI, 2, "bad-leaf", Revision(TEXT, "step1"))["ok"])
        self.assertFalse(analyze(server(publish(BAD), definition(3)), URI, 3, "restore", Revision(TEXT))["ok"])

    def test_mispaired_or_missing_response(self):
        for messages in ((publish(uri="other"),), (publish(version=1),), (definition(2),),
                         (publish(), publish(), definition(2)), (publish(), definition(1)),
                         (publish(), definition(2, 1)), (publish(), {"id": 2, "error": {}}), ()):
            with self.subTest(messages=messages), self.assertRaises(ValueError):
                analyze(server(*messages), URI, 2, "leaf", Revision(TEXT))

    def test_frame_and_timeout(self):
        header, payload = frame("open", {"text": TEXT}).split(b"\r\n\r\n")
        self.assertEqual(header, f"Content-Length: {len(payload)}".encode())
        with self.assertRaisesRegex(ValueError, "truncated"):
            exchange(SimpleNamespace(stdin=BytesIO(), stdout=BytesIO(header + b"\r\n\r\n" + payload[:-1])), b"")
        original = signal.getsignal(signal.SIGALRM)
        with self.assertRaises(TimeoutError), deadline(30):
            signal.raise_signal(signal.SIGALRM)
        self.assertIs(signal.getsignal(signal.SIGALRM), original)


if __name__ == "__main__":
    unittest.main()
