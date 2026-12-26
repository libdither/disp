#!/usr/bin/env python
"""Deterministic zero-SSH unit tests for Cross-Machine Hub Sync Bridge (`scripts/rsi/hub_sync.py`)."""

from __future__ import annotations

import base64
import datetime as dt
import hashlib
import json
import os
from pathlib import Path
import signal
import subprocess
import sys
import tempfile
import unittest
from typing import Any, Callable

ROOT = Path(__file__).resolve().parents[2]
if str(ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(ROOT / "scripts"))

from rsi.blackboard import post_record, read_blackboard_view
from rsi.common import read_json, read_jsonl
from rsi.hub import HubState
from rsi.hub_sync import (
    DEFAULT_REMOTE_STATE_DIR,
    DEFAULT_SYNC_CMD,
    RESPONSE_MARKER,
    RemoteSpec,
    SyncVerificationError,
    build_remote_python_command,
    build_transport_cmd,
    parse_remote_response,
    scrubbed_subprocess_env,
    sync_all_remotes,
    validate_remote_name,
    validate_remote_state_dir,
    verify_artifact_object,
)


class FakeClock:
    def __init__(self, start: dt.datetime | None = None) -> None:
        self.current = start or dt.datetime(2026, 7, 1, 12, 0, 0, tzinfo=dt.timezone.utc)

    def __call__(self) -> dt.datetime:
        return self.current

    def advance(self, seconds: float) -> dt.datetime:
        self.current = self.current + dt.timedelta(seconds=seconds)
        return self.current


def make_local_transport_runner(
    *,
    interceptor: Callable[[str, dict[str, Any], Callable[[], tuple[int, bytes, bytes]]], tuple[int, bytes, bytes]] | None = None,
    recorded_argvs: list[list[str]] | None = None,
) -> Callable[[list[str], bytes, float], tuple[int, bytes, bytes]]:
    """Injectable local runner executing the exact remote python payload locally (zero SSH/network)."""

    def _run(argv: list[str], stdin_bytes: bytes, timeout_s: float) -> tuple[int, bytes, bytes]:
        if recorded_argvs is not None:
            recorded_argvs.append(list(argv))
        # Verify transport shape: `spark-run <remote> --no-sync -- python -c '...'`
        remote = argv[1]
        remote_py_cmd = argv[-1]
        prefix = "python -c '"
        if not (remote_py_cmd.startswith(prefix) and remote_py_cmd.endswith("'")):
            raise AssertionError(f"unexpected remote command shape: {remote_py_cmd[:80]!r}")
        py_code = remote_py_cmd[len(prefix):-1]
        req_obj = json.loads(stdin_bytes.decode("utf-8"))

        def _exec_real() -> tuple[int, bytes, bytes]:
            proc = subprocess.run(
                [sys.executable, "-c", py_code],
                input=stdin_bytes,
                capture_output=True,
                timeout=timeout_s,
                env=scrubbed_subprocess_env(),
            )
            return proc.returncode, proc.stdout, proc.stderr

        if interceptor is not None:
            return interceptor(remote, req_obj, _exec_real)
        return _exec_real()

    return _run


class HubSyncTests(unittest.TestCase):
    def test_transport_validation_env_scrubbing_and_artifact_guards(self) -> None:
        # Outbound-only transport command construction.
        cmd_spark = build_transport_cmd("spark-run", "worker-a", "python -c 'pass'")
        self.assertEqual(cmd_spark, ["spark-run", "worker-a", "--no-sync", "--", "python -c 'pass'"])

        cmd_ssh = build_transport_cmd("ssh", "worker-b", "python -c 'pass'")
        self.assertEqual(cmd_ssh[0], "ssh")
        self.assertIn("-T", cmd_ssh)
        self.assertIn("ClearAllForwardings=yes", cmd_ssh)
        self.assertIn("BatchMode=yes", cmd_ssh)
        self.assertEqual(cmd_ssh[-3:], ["--", "worker-b", "python -c 'pass'"])

        # Legitimate ssh flags taking non-forwarding path/port arguments remain allowed.
        cmd_ssh_key = build_transport_cmd("ssh -i /tmp/id_Remote -p 2222", "worker-b", "python -c 'pass'")
        self.assertEqual(cmd_ssh_key[:5], ["ssh", "-i", "/tmp/id_Remote", "-p", "2222"])
        self.assertEqual(cmd_ssh_key[-3:], ["--", "worker-b", "python -c 'pass'"])

        # Port forwarding flags, bundled forwarding flags, and dangerous -o/--option values are forbidden.
        for bad_cmd in (
            "ssh -R 8080:127.0.0.1:8080",
            "ssh -L 5190:127.0.0.1:5190",
            "ssh -D 1080",
            "ssh -W host:22",
            "ssh -NR 8080:127.0.0.1:8080",
            "ssh -fNL 5190:127.0.0.1:5190",
            "ssh -fW host:22",
            "ssh -o RemoteForward=8080:127.0.0.1:8080",
            "ssh -o LocalForward=5190:127.0.0.1:5190",
            "ssh -o DynamicForward=1080",
            "ssh -o ClearAllForwardings=no",
            "ssh -o clearallforwardings=no",
            "ssh -oGatewayPorts=yes",
            "ssh -NoRemoteForward=8080:127.0.0.1:8080",
            "ssh --option RemoteForward=8080:127.0.0.1:8080",
            "ssh --option=PermitLocalCommand=yes",
            "ssh -o ProxyCommand=evil",
            "ssh --",
        ):
            with self.assertRaises(ValueError, msg=f"expected rejection for {bad_cmd!r}"):
                build_transport_cmd(bad_cmd, "worker-a", "python -c 'pass'")

        # Compressed remote agent command stays compact (zlib-compressed).
        py_cmd = build_remote_python_command()
        self.assertIn("zlib.decompress", py_cmd)
        self.assertLess(len(py_cmd), 8192)

        # Remote name validation blocks option injection and traversal.
        for bad_host in ("", "-oProxyCommand=evil", "../evil", "host name", "host;rm", "a/b"):
            with self.assertRaises(ValueError):
                validate_remote_name(bad_host)

        # Remote state dir validation blocks traversal, relative paths, metachars, and T3 userdata.
        for bad_dir in ("", "relative/dir", "/tmp/../etc", "/tmp/a;id", "/tmp/$(id)", "~/.t3/userdata/rsi"):
            with self.assertRaises(ValueError):
                validate_remote_state_dir(bad_dir)
        self.assertEqual(validate_remote_state_dir("~/.local/state/disp-rsi"), "~/.local/state/disp-rsi")
        self.assertEqual(validate_remote_state_dir("/tmp/disp-rsi-test"), "/tmp/disp-rsi-test")

        # Subprocess env scrubbing strips tokens/keys/secrets.
        old_env = {k: os.environ.get(k) for k in ("DISP_RSI_HUB_TOKEN", "OPENAI_API_KEY", "GITHUB_TOKEN")}
        try:
            os.environ["DISP_RSI_HUB_TOKEN"] = "tok-secret-value-1234567890"
            os.environ["OPENAI_API_KEY"] = "sk" + "-synthetic" + "1" * 20
            os.environ["GITHUB_TOKEN"] = "ghp" + "_synthetic" + "1" * 20
            env = scrubbed_subprocess_env()
            self.assertNotIn("DISP_RSI_HUB_TOKEN", env)
            self.assertNotIn("OPENAI_API_KEY", env)
            self.assertNotIn("GITHUB_TOKEN", env)
            self.assertIn("PATH", env)
        finally:
            for k, v in old_env.items():
                if v is None:
                    os.environ.pop(k, None)
                else:
                    os.environ[k] = v

        # Artifact verification catches SHA-256 tamper, bad digest, size overflow, bad magic, and secrets.
        good_rule = b'{"rules": [1, 2, 3]}\n'
        good_sha = hashlib.sha256(good_rule).hexdigest()
        good_meta = {"sha256": good_sha, "kind": "wire_rule", "size": len(good_rule), "meta": {"n": 3}}
        verified = verify_artifact_object(good_sha, good_rule, good_meta, max_bytes=4096)
        self.assertEqual(verified["sha256"], good_sha)

        with self.assertRaises(SyncVerificationError):
            verify_artifact_object(good_sha, b"tampered", good_meta, max_bytes=4096)
        with self.assertRaises(SyncVerificationError):
            verify_artifact_object("../" + "a" * 61, good_rule, good_meta, max_bytes=4096)
        with self.assertRaises(SyncVerificationError):
            verify_artifact_object(good_sha, good_rule, good_meta, max_bytes=4)
        with self.assertRaises(SyncVerificationError):
            elf_bad = b"NOT_ELF_BYTES"
            elf_sha = hashlib.sha256(elf_bad).hexdigest()
            verify_artifact_object(elf_sha, elf_bad, {"sha256": elf_sha, "kind": "view_elf", "size": len(elf_bad)}, max_bytes=4096)
        with self.assertRaises(SyncVerificationError):
            bin_bad = b"plain text not executable"
            bin_sha = hashlib.sha256(bin_bad).hexdigest()
            verify_artifact_object(bin_sha, bin_bad, {"sha256": bin_sha, "kind": "binary", "size": len(bin_bad)}, max_bytes=4096)
        with self.assertRaises(SyncVerificationError):
            secret_bytes = ("-----BEGIN " + "PRIVATE KEY-----\nabc\n").encode("utf-8")
            sec_sha = hashlib.sha256(secret_bytes).hexdigest()
            verify_artifact_object(sec_sha, secret_bytes, {"sha256": sec_sha, "kind": "receipt", "size": len(secret_bytes)}, max_bytes=4096)

        # Framed response parser ignores wrapper noise lines.
        noisy = b"wrapper notice: connecting...\n" + RESPONSE_MARKER.encode() + b'{"ok":true,"n":7}\n'
        self.assertEqual(parse_remote_response(noisy), {"ok": True, "n": 7})

    def test_bidirectional_cas_delta_tamper_and_traversal_rejection(self) -> None:
        clock = FakeClock()
        with tempfile.TemporaryDirectory(prefix="disp-sync-cas-") as td:
            base = Path(td)
            ctrl_dir = base / "ctrl"
            rem_dir = base / "rem-a"

            ctrl_hub = HubState(ctrl_dir, clock=clock)
            rem_hub = HubState(rem_dir, clock=clock)

            # Seed control CAS with a wire_rule and a binary.
            c_rule = b'{"source": "control"}\n'
            c_rule_sha = hashlib.sha256(c_rule).hexdigest()
            ctrl_hub.put_artifact(c_rule_sha, c_rule, kind="wire_rule", producer="ctrl-agent")

            c_bin = b"\x7fELF\x02\x01\x01\x00" + b"\x00" * 24
            c_bin_sha = hashlib.sha256(c_bin).hexdigest()
            ctrl_hub.put_artifact(c_bin_sha, c_bin, kind="binary", producer="ctrl-build")

            # Seed remote CAS with a receipt, a valid view_elf, and an oversized receipt.
            r_rcpt = b'{"ok": true, "checked": 42}\n'
            r_rcpt_sha = hashlib.sha256(r_rcpt).hexdigest()
            rem_hub.put_artifact(r_rcpt_sha, r_rcpt, kind="receipt", producer="rem-worker")

            r_elf = b"\x7fELF\x02\x01\x01\x00" + b"\x90" * 32
            r_elf_sha = hashlib.sha256(r_elf).hexdigest()
            rem_hub.put_artifact(r_elf_sha, r_elf, kind="view_elf", producer="rem-worker")

            r_big = b"x" * 2048
            r_big_sha = hashlib.sha256(r_big).hexdigest()
            rem_hub.put_artifact(r_big_sha, r_big, kind="receipt", producer="rem-worker")

            argvs: list[list[str]] = []
            runner = make_local_transport_runner(recorded_argvs=argvs)
            target = RemoteSpec(name="worker-a", remote_state_dir=str(rem_dir))

            # Pass 1: bidirectional delta sync with max_bytes=1024 skips r_big cleanly.
            rep1 = sync_all_remotes(ctrl_dir, [target], max_bytes=1024, runner=runner, clock=clock)
            r1 = rep1["remotes"]["worker-a"]
            self.assertTrue(r1["ok"])
            self.assertEqual(r1["cas"]["pushed"], 2)
            self.assertEqual(r1["cas"]["pulled"], 2)
            self.assertEqual(r1["cas"]["skipped_too_large"], 1)
            self.assertEqual(r1["cas"]["rejected"], 0)

            # Verify exact content on both sides and r_big absent from control.
            self.assertTrue(rem_hub.artifact_exists(c_rule_sha))
            self.assertTrue(rem_hub.artifact_exists(c_bin_sha))
            self.assertTrue(ctrl_hub.artifact_exists(r_rcpt_sha))
            self.assertTrue(ctrl_hub.artifact_exists(r_elf_sha))
            self.assertFalse(ctrl_hub.artifact_exists(r_big_sha))
            self.assertEqual(ctrl_hub.get_verified_blob_path(r_elf_sha)[0].read_bytes(), r_elf)
            # Confirm spark-run --no-sync transport was used.
            self.assertTrue(all(a[:4] == ["spark-run", "worker-a", "--no-sync", "--"] for a in argvs))

            # Pass 2: completely idempotent (zero delta transfer, only 1 snapshot RPC).
            argvs.clear()
            rep2 = sync_all_remotes(ctrl_dir, [target], max_bytes=1024, runner=runner, clock=clock)
            r2 = rep2["remotes"]["worker-a"]
            self.assertTrue(r2["ok"])
            self.assertEqual(r2["cas"]["pushed"], 0)
            self.assertEqual(r2["cas"]["pulled"], 0)
            self.assertEqual(len(argvs), 1)

            # Tamper + path-traversal test: add a new remote blob, then tamper with it in transit
            # AND inject a malicious `../evil` key into the remote snapshot inventory.
            tampered_orig = b'{"clean": true}\n'
            tampered_sha = hashlib.sha256(tampered_orig).hexdigest()
            rem_hub.put_artifact(tampered_sha, tampered_orig, kind="receipt", producer="rem-worker")

            bad_elf_data = b"NOT-AN-ELF-HEADER"
            bad_elf_sha = hashlib.sha256(bad_elf_data).hexdigest()
            rem_hub.put_artifact(bad_elf_sha, bad_elf_data, kind="view_elf", producer="rem-worker")

            def _tamper_interceptor(
                remote: str,
                req: dict[str, Any],
                real_call: Callable[[], tuple[int, bytes, bytes]],
            ) -> tuple[int, bytes, bytes]:
                rc, out_b, err_b = real_call()
                obj = parse_remote_response(out_b)
                if req.get("op") == "snapshot":
                    obj["cas"]["../../etc/passwd"] = {"sha256": "../../etc/passwd", "kind": "receipt", "size": 5}
                elif req.get("op") == "get_blob" and req.get("sha256") == tampered_sha:
                    # Flip bytes in transit so SHA-256 fails on control!
                    obj["data_b64"] = base64.b64encode(b'{"clean": false}\n').decode("ascii")
                framed = (RESPONSE_MARKER + json.dumps(obj) + "\n").encode("utf-8")
                return rc, framed, err_b

            tamper_runner = make_local_transport_runner(interceptor=_tamper_interceptor)
            rep3 = sync_all_remotes(ctrl_dir, [target], max_bytes=4096, runner=tamper_runner, clock=clock)
            r3 = rep3["remotes"]["worker-a"]
            self.assertTrue(r3["ok"])
            # 3 rejections: path traversal key, SHA-256 tampered blob, and bad ELF magic blob.
            self.assertEqual(r3["cas"]["rejected"], 3)
            self.assertFalse(ctrl_hub.artifact_exists(tampered_sha))
            self.assertFalse(ctrl_hub.artifact_exists(bad_elf_sha))
            # Verify no stray temp files were left behind in control CAS shard directories.
            shard = ctrl_hub.cas_blobs_dir / tampered_sha[:2]
            if shard.is_dir():
                self.assertEqual(list(shard.glob(f".{tampered_sha}*")), [])

    def test_task_queue_bridge_capabilities_results_and_idempotency(self) -> None:
        clock = FakeClock()
        with tempfile.TemporaryDirectory(prefix="disp-sync-tasks-") as td:
            base = Path(td)
            ctrl_dir = base / "ctrl"
            rem_dir = base / "rem-arm"

            ctrl_hub = HubState(ctrl_dir, clock=clock)
            rem_hub = HubState(rem_dir, clock=clock)

            # Register a non-GPU aarch64 worker on remote supporting noop_echo + wire_discover.
            rem_hub.lease_task({
                "worker_id": "w-arm-1",
                "host": "arm-node",
                "arch": "aarch64",
                "cores": 20,
                "gpu": False,
                "capabilities": ["noop_echo", "wire_discover"],
            })

            # Seed control CAS input artifact + 4 tasks with different requirements.
            in_data = b'{"target": "unary"}\n'
            in_sha = hashlib.sha256(in_data).hexdigest()
            ctrl_hub.put_artifact(in_sha, in_data, kind="wire_rule", producer="ctrl")

            ctrl_hub.enqueue_task({
                "task_id": "t-arm-wire",
                "kind": "wire_discover",
                "arch": "aarch64",
                "requires_gpu": False,
                "priority": 10,
                "input_artifacts": [in_sha],
                "payload": {"max_k": 5},
            })
            ctrl_hub.enqueue_task({
                "task_id": "t-gpu-only",
                "kind": "wire_discover",
                "arch": "aarch64",
                "requires_gpu": True,
                "payload": {},
            })
            ctrl_hub.enqueue_task({
                "task_id": "t-x86-only",
                "kind": "disp_verify",
                "arch": "x86_64",
                "payload": {},
            })
            ctrl_hub.enqueue_task({
                "task_id": "t-cap-mismatch",
                "kind": "disp_verify",
                "arch": "any",
                "payload": {},
            })

            runner = make_local_transport_runner()
            target = RemoteSpec(name="worker-arm", remote_state_dir=str(rem_dir))

            # Sync 1: pushes in_sha + ONLY t-arm-wire; pulls w-arm-1 worker heartbeat.
            rep1 = sync_all_remotes(ctrl_dir, [target], runner=runner, clock=clock)
            r1 = rep1["remotes"]["worker-arm"]
            self.assertTrue(r1["ok"])
            self.assertEqual(r1["cas"]["pushed"], 1)
            self.assertEqual(r1["tasks"]["pushed"], 1)
            self.assertEqual(r1["tasks"]["skipped_incompatible"], 3)
            self.assertEqual(r1["workers"]["synced"], 1)

            self.assertEqual(rem_hub.get_task("t-arm-wire")["status"], "pending")
            self.assertNotIn("t-gpu-only", read_json(rem_hub.queue_path)["tasks"])
            self.assertNotIn("t-x86-only", read_json(rem_hub.queue_path)["tasks"])
            self.assertNotIn("t-cap-mismatch", read_json(rem_hub.queue_path)["tasks"])

            ctrl_workers = read_json(ctrl_hub.workers_path)["workers"]
            self.assertIn("w-arm-1", ctrl_workers)
            self.assertEqual(ctrl_workers["w-arm-1"]["remote"], "worker-arm")

            # Sync 2 before worker runs: idempotent (no duplicate push).
            rep2 = sync_all_remotes(ctrl_dir, [target], runner=runner, clock=clock)
            self.assertEqual(rep2["remotes"]["worker-arm"]["tasks"]["pushed"], 0)

            # Remote worker leases t-arm-wire -> Sync 3 reflects leased state on control.
            leased = rem_hub.lease_task({
                "worker_id": "w-arm-1",
                "host": "arm-node",
                "arch": "aarch64",
                "cores": 20,
                "gpu": False,
                "capabilities": ["noop_echo", "wire_discover"],
            })
            self.assertEqual(leased["task_id"], "t-arm-wire")
            clock.advance(5)
            rep3 = sync_all_remotes(ctrl_dir, [target], runner=runner, clock=clock)
            self.assertEqual(rep3["remotes"]["worker-arm"]["tasks"]["pulled"], 1)
            self.assertEqual(ctrl_hub.get_task("t-arm-wire")["status"], "leased")
            self.assertEqual(ctrl_hub.get_task("t-arm-wire")["leased_by"], "w-arm-1")

            # Remote worker publishes output artifact and completes t-arm-wire; also a failed remote task.
            out_bytes = b'{"rules_discovered": 11}\n'
            out_sha = hashlib.sha256(out_bytes).hexdigest()
            rem_hub.put_artifact(out_sha, out_bytes, kind="wire_rule", producer="w-arm-1", task_id="t-arm-wire")
            rem_hub.complete_task({
                "worker_id": "w-arm-1",
                "task_id": "t-arm-wire",
                "status": "done",
                "result": {"rules_discovered": 11},
                "output_artifacts": [out_sha],
                "elapsed_s": 4.2,
            })

            rem_hub.enqueue_task({"task_id": "t-rem-fail", "kind": "noop_echo", "arch": "aarch64", "payload": {}})
            rem_hub.lease_task({"worker_id": "w-arm-1", "arch": "aarch64", "capabilities": ["noop_echo"]})
            rem_hub.complete_task({
                "worker_id": "w-arm-1",
                "task_id": "t-rem-fail",
                "status": "failed",
                "error": "synthetic failure",
                "elapsed_s": 0.3,
            })

            clock.advance(10)
            rep4 = sync_all_remotes(ctrl_dir, [target], runner=runner, clock=clock)
            r4 = rep4["remotes"]["worker-arm"]
            self.assertTrue(r4["ok"])
            self.assertEqual(r4["cas"]["pulled"], 1)
            self.assertEqual(r4["tasks"]["pulled"], 2)

            done_ctrl = ctrl_hub.get_task("t-arm-wire")
            self.assertEqual(done_ctrl["status"], "done")
            self.assertEqual(done_ctrl["result"], {"rules_discovered": 11})
            self.assertEqual(done_ctrl["output_artifacts"], [out_sha])
            self.assertTrue(ctrl_hub.artifact_exists(out_sha))

            fail_ctrl = ctrl_hub.get_task("t-rem-fail")
            self.assertEqual(fail_ctrl["status"], "failed")
            self.assertEqual(fail_ctrl["error"], "synthetic failure")

            # Sync 5: completely idempotent (zero re-pulls or re-pushes).
            rep5 = sync_all_remotes(ctrl_dir, [target], runner=runner, clock=clock)
            self.assertEqual(rep5["remotes"]["worker-arm"]["tasks"]["pushed"], 0)
            self.assertEqual(rep5["remotes"]["worker-arm"]["tasks"]["pulled"], 0)
            self.assertEqual(rep5["remotes"]["worker-arm"]["cas"]["pulled"], 0)

            # Verify control refuses done task if output artifact fails tamper verification or task_id has traversal.
            ctrl_hub.enqueue_task({"task_id": "t-tamper-out", "kind": "noop_echo", "arch": "any", "payload": {}})
            fake_sha = "b" * 64

            def _bad_task_interceptor(
                remote: str,
                req: dict[str, Any],
                real_call: Callable[[], tuple[int, bytes, bytes]],
            ) -> tuple[int, bytes, bytes]:
                rc, out_b, err_b = real_call()
                obj = parse_remote_response(out_b)
                if req.get("op") == "snapshot":
                    obj["tasks"]["t-tamper-out"] = {
                        "task_id": "t-tamper-out",
                        "kind": "noop_echo",
                        "status": "done",
                        "output_artifacts": [fake_sha],
                        "input_artifacts": [],
                        "result": {"ok": True},
                    }
                    obj["tasks"]["../escape-task"] = {
                        "task_id": "../escape-task",
                        "kind": "noop_echo",
                        "status": "done",
                        "output_artifacts": [],
                        "input_artifacts": [],
                    }
                return rc, (RESPONSE_MARKER + json.dumps(obj) + "\n").encode("utf-8"), err_b

            rep6 = sync_all_remotes(
                ctrl_dir,
                [target],
                runner=make_local_transport_runner(interceptor=_bad_task_interceptor),
                clock=clock,
            )
            self.assertGreaterEqual(rep6["remotes"]["worker-arm"]["tasks"]["rejected"], 2)
            self.assertEqual(ctrl_hub.get_task("t-tamper-out")["status"], "pending")
            self.assertNotIn("../escape-task", read_json(ctrl_hub.queue_path)["tasks"])

    def test_blackboard_bidirectional_merge_dedup_and_order(self) -> None:
        clock = FakeClock()
        with tempfile.TemporaryDirectory(prefix="disp-sync-bb-") as td:
            base = Path(td)
            ctrl_hub_dir = base / "ctrl-hub"
            ctrl_bb_dir = base / "ctrl-bb"
            rem_dir = base / "rem-bb"

            t0 = dt.datetime(2026, 7, 1, 10, 0, 0, tzinfo=dt.timezone.utc)
            post_record(ctrl_bb_dir, kind="finding", author="ctrl-a", topic="t1", summary="ctrl note 1", record_id="bb-c1", ts=t0)
            post_record(ctrl_bb_dir, kind="finding", author="both", topic="t2", summary="shared note", record_id="bb-shared", ts=t0 + dt.timedelta(seconds=20))
            post_record(ctrl_bb_dir, kind="alert", author="ctrl-a", topic="t3", summary="ctrl note 2", record_id="bb-c2", ts=t0 + dt.timedelta(seconds=50))

            post_record(rem_dir, kind="tool", author="rem-b", topic="t1", summary="remote note 1", record_id="bb-r1", ts=t0 + dt.timedelta(seconds=10))
            post_record(rem_dir, kind="finding", author="both", topic="t2", summary="shared note", record_id="bb-shared", ts=t0 + dt.timedelta(seconds=20))
            post_record(rem_dir, kind="finding", author="rem-b", topic="t4", summary="remote note 2", record_id="bb-r2", ts=t0 + dt.timedelta(seconds=40))

            # Secret-bearing note on remote must be rejected and never merged into control.
            post_record(
                rem_dir,
                kind="alert",
                author="rem-b",
                topic="leak",
                summary="leaked " + "ghp_" + "A" * 24,
                record_id="bb-secret",
                ts=t0 + dt.timedelta(seconds=30),
            )

            runner = make_local_transport_runner()
            target = RemoteSpec(name="worker-bb", remote_state_dir=str(rem_dir))

            rep1 = sync_all_remotes(ctrl_hub_dir, [target], blackboard_dir=ctrl_bb_dir, runner=runner, clock=clock)
            r1 = rep1["remotes"]["worker-bb"]
            self.assertTrue(r1["ok"])
            self.assertEqual(r1["blackboard"]["pulled"], 2)
            self.assertEqual(r1["blackboard"]["pushed"], 2)
            self.assertEqual(r1["blackboard"]["rejected"], 1)

            ctrl_rows = read_jsonl(ctrl_bb_dir / "blackboard.jsonl")
            rem_rows = read_jsonl(rem_dir / "blackboard.jsonl")

            ctrl_ids = [r["id"] for r in ctrl_rows]
            self.assertEqual(ctrl_ids, ["bb-c1", "bb-r1", "bb-shared", "bb-r2", "bb-c2"])
            self.assertNotIn("bb-secret", ctrl_ids)

            rem_ids = [r["id"] for r in rem_rows]
            self.assertEqual(rem_ids, ["bb-c1", "bb-r1", "bb-shared", "bb-secret", "bb-r2", "bb-c2"])

            # Active blackboard view works cleanly on merged log.
            view = read_blackboard_view(ctrl_bb_dir, now=t0 + dt.timedelta(seconds=60))
            self.assertEqual(view["total_records"], 5)

            # Second sync is strictly idempotent (zero duplicates, zero new writes).
            rep2 = sync_all_remotes(ctrl_hub_dir, [target], blackboard_dir=ctrl_bb_dir, runner=runner, clock=clock)
            self.assertEqual(rep2["remotes"]["worker-bb"]["blackboard"]["pulled"], 0)
            self.assertEqual(rep2["remotes"]["worker-bb"]["blackboard"]["pushed"], 0)
            self.assertEqual([r["id"] for r in read_jsonl(ctrl_bb_dir / "blackboard.jsonl")], ctrl_ids)

    def test_per_remote_fault_isolation_and_status_reporting(self) -> None:
        clock = FakeClock()
        with tempfile.TemporaryDirectory(prefix="disp-sync-fault-") as td:
            base = Path(td)
            ctrl_dir = base / "ctrl"
            ok_dir = base / "rem-ok"
            bad_timeout_dir = base / "rem-timeout"
            bad_err_dir = base / "rem-err"

            ok_hub = HubState(ok_dir, clock=clock)
            blob = b'{"from": "healthy-remote"}\n'
            sha = hashlib.sha256(blob).hexdigest()
            ok_hub.put_artifact(sha, blob, kind="receipt", producer="ok-worker")

            def _fault_interceptor(
                remote: str,
                req: dict[str, Any],
                real_call: Callable[[], tuple[int, bytes, bytes]],
            ) -> tuple[int, bytes, bytes]:
                if remote == "remote-timeout":
                    raise subprocess.TimeoutExpired(cmd=["spark-run", remote], timeout=5.0)
                if remote == "remote-err":
                    return 255, b"", b"ssh: connection refused"
                return real_call()

            runner = make_local_transport_runner(interceptor=_fault_interceptor)
            targets = [
                RemoteSpec(name="remote-timeout", remote_state_dir=str(bad_timeout_dir)),
                RemoteSpec(name="remote-err", remote_state_dir=str(bad_err_dir)),
                RemoteSpec(name="remote-ok", remote_state_dir=str(ok_dir)),
            ]

            rep = sync_all_remotes(ctrl_dir, targets, timeout_s=5.0, runner=runner, clock=clock)
            self.assertEqual(rep["totals"]["remotes_total"], 3)
            self.assertEqual(rep["totals"]["remotes_ok"], 1)
            self.assertEqual(rep["totals"]["remotes_error"], 2)

            self.assertFalse(rep["remotes"]["remote-timeout"]["ok"])
            self.assertIn("timed out", rep["remotes"]["remote-timeout"]["error"])
            self.assertFalse(rep["remotes"]["remote-err"]["ok"])
            self.assertIn("connection refused", rep["remotes"]["remote-err"]["error"])
            self.assertTrue(rep["remotes"]["remote-ok"]["ok"])
            self.assertEqual(rep["remotes"]["remote-ok"]["cas"]["pulled"], 1)

            # Verify persisted `hub_sync_status.json` matches report and has zero absolute path leaks.
            status_path = ctrl_dir / "hub_sync_status.json"
            self.assertTrue(status_path.is_file())
            saved = read_json(status_path)
            self.assertEqual(saved["totals"], rep["totals"])
            self.assertTrue(HubState(ctrl_dir, clock=clock).artifact_exists(sha))

            # If remote-ok fails on a later cycle, last_ok_ts is preserved.
            first_ok_ts = saved["remotes"]["remote-ok"]["last_ok_ts"]
            clock.advance(60)

            def _all_fail(
                remote: str,
                req: dict[str, Any],
                real_call: Callable[[], tuple[int, bytes, bytes]],
            ) -> tuple[int, bytes, bytes]:
                return 255, b"", b"temporary outage"

            rep2 = sync_all_remotes(
                ctrl_dir,
                [RemoteSpec(name="remote-ok", remote_state_dir=str(ok_dir))],
                runner=make_local_transport_runner(interceptor=_all_fail),
                clock=clock,
            )
            self.assertFalse(rep2["remotes"]["remote-ok"]["ok"])
            self.assertEqual(rep2["remotes"]["remote-ok"]["last_ok_ts"], first_ok_ts)

    def test_remote_lease_heartbeat_renewal_prevents_expiry(self) -> None:
        """CAP #1: leased->leased heartbeats propagate renewed lease_expires_at, updated_at, and attempts."""
        clock = FakeClock()
        with tempfile.TemporaryDirectory(prefix="disp-sync-hb-") as td:
            base = Path(td)
            ctrl_dir = base / "ctrl"
            rem_dir = base / "rem"
            ctrl_hub = HubState(ctrl_dir, clock=clock)
            rem_hub = HubState(rem_dir, clock=clock)

            rem_hub.lease_task({"worker_id": "w-long", "host": "n1", "arch": "any", "capabilities": ["noop_echo"]})
            ctrl_hub.enqueue_task({
                "task_id": "t-long",
                "kind": "noop_echo",
                "arch": "any",
                "lease_s": 60,
                "max_attempts": 1,
                "payload": {},
            })

            runner = make_local_transport_runner()
            target = RemoteSpec(name="worker-hb", remote_state_dir=str(rem_dir))

            # Sync 1 pushes t-long with bridge lease sync:worker-hb (attempts=0).
            rep1 = sync_all_remotes(ctrl_dir, [target], runner=runner, clock=clock)
            self.assertTrue(rep1["remotes"]["worker-hb"]["ok"])
            t1 = ctrl_hub.get_task("t-long")
            self.assertEqual(t1["status"], "leased")
            self.assertEqual(t1["leased_by"], "sync:worker-hb")
            self.assertEqual(t1["attempts"], 0)

            # Remote worker leases t-long (expires at t0+60s). Sync 2 transitions to real worker lease.
            rem_hub.lease_task({"worker_id": "w-long", "host": "n1", "arch": "any", "capabilities": ["noop_echo"]})
            rep2 = sync_all_remotes(ctrl_dir, [target], runner=runner, clock=clock)
            self.assertEqual(rep2["remotes"]["worker-hb"]["tasks"]["pulled"], 1)
            t2 = ctrl_hub.get_task("t-long")
            self.assertEqual(t2["status"], "leased")
            self.assertEqual(t2["leased_by"], "w-long")
            self.assertEqual(t2["attempts"], 1)
            orig_exp = t2["lease_expires_at"]

            # Advance +40s, worker heartbeats (extends to t0+100s). Sync 3 propagates renewed expiry.
            clock.advance(40)
            rem_hb = rem_hub.heartbeat_task({"worker_id": "w-long", "task_id": "t-long"})
            self.assertGreater(rem_hb["lease_expires_at"], orig_exp)
            rep3 = sync_all_remotes(ctrl_dir, [target], runner=runner, clock=clock)
            self.assertEqual(rep3["remotes"]["worker-hb"]["tasks"]["pulled"], 1)
            t3 = ctrl_hub.get_task("t-long")
            self.assertEqual(t3["lease_expires_at"], rem_hb["lease_expires_at"])
            self.assertEqual(t3["updated_at"], rem_hb["updated_at"])

            # Re-sync without a new heartbeat is strictly idempotent.
            rep3b = sync_all_remotes(ctrl_dir, [target], runner=runner, clock=clock)
            self.assertEqual(rep3b["remotes"]["worker-hb"]["tasks"]["pulled"], 0)

            # Advance +40s (t0+80s, PAST original t0+60s expiry): must stay leased and block local workers.
            clock.advance(40)
            self.assertEqual(ctrl_hub.get_task("t-long")["status"], "leased")
            self.assertIsNone(ctrl_hub.lease_task({"worker_id": "w-ctrl-local", "arch": "any"}))

            # Remote completes t-long with verified output -> Sync 4 pulls done cleanly.
            out_b = b'{"done": true}\n'
            out_sha = hashlib.sha256(out_b).hexdigest()
            rem_hub.put_artifact(out_sha, out_b, kind="receipt", producer="w-long", task_id="t-long")
            rem_hub.complete_task({
                "worker_id": "w-long",
                "task_id": "t-long",
                "status": "done",
                "result": {"ok": True},
                "output_artifacts": [out_sha],
                "elapsed_s": 80.0,
            })
            rep4 = sync_all_remotes(ctrl_dir, [target], runner=runner, clock=clock)
            self.assertEqual(rep4["remotes"]["worker-hb"]["tasks"]["pulled"], 1)
            self.assertEqual(ctrl_hub.get_task("t-long")["status"], "done")
            self.assertTrue(ctrl_hub.artifact_exists(out_sha))

    def test_bridge_lease_blocks_local_double_lease_and_fails_over_on_outage(self) -> None:
        """CAP #2: bridge leases prevent local double-leasing, renew while remote owns, and auto-failover on outage."""
        clock = FakeClock()
        with tempfile.TemporaryDirectory(prefix="disp-sync-bridge-") as td:
            base = Path(td)
            ctrl_dir = base / "ctrl"
            rem_a_dir = base / "rem-a"
            rem_b_dir = base / "rem-b"
            ctrl_hub = HubState(ctrl_dir, clock=clock)
            rem_a_hub = HubState(rem_a_dir, clock=clock)
            rem_b_hub = HubState(rem_b_dir, clock=clock)

            ctrl_hub.enqueue_task({
                "task_id": "t-failover",
                "kind": "noop_echo",
                "arch": "any",
                "lease_s": 60,
                "max_attempts": 1,
                "payload": {},
            })
            ctrl_hub.enqueue_task({
                "task_id": "t-local-fallback",
                "kind": "noop_echo",
                "arch": "any",
                "lease_s": 60,
                "max_attempts": 1,
                "payload": {},
            })

            runner = make_local_transport_runner()
            spec_a = RemoteSpec(name="remote-a", remote_state_dir=str(rem_a_dir))
            spec_b = RemoteSpec(name="remote-b", remote_state_dir=str(rem_b_dir))

            # Sync 1 pushes both tasks to remote-a under bridge leases (attempts=0, no dispatched_remote field).
            rep1 = sync_all_remotes(ctrl_dir, [spec_a], runner=runner, clock=clock)
            self.assertEqual(rep1["remotes"]["remote-a"]["tasks"]["pushed"], 2)
            t_fo = ctrl_hub.get_task("t-failover")
            self.assertEqual(t_fo["status"], "leased")
            self.assertEqual(t_fo["leased_by"], "sync:remote-a")
            self.assertEqual(t_fo["attempts"], 0)
            self.assertNotIn("dispatched_remote", t_fo)
            self.assertNotIn("dispatched_at", t_fo)
            exp1 = t_fo["lease_expires_at"]

            # Local control worker MUST NOT double-lease bridge-leased tasks.
            self.assertIsNone(ctrl_hub.lease_task({"worker_id": "w-local", "arch": "any"}))

            # Advance +40s while remote-a still owns tasks as pending -> bridge lease expiry renews forward.
            clock.advance(40)
            rep2 = sync_all_remotes(ctrl_dir, [spec_a], runner=runner, clock=clock)
            self.assertTrue(rep2["remotes"]["remote-a"]["ok"])
            t_fo2 = ctrl_hub.get_task("t-failover")
            self.assertEqual(t_fo2["leased_by"], "sync:remote-a")
            self.assertEqual(t_fo2["attempts"], 0)
            self.assertGreater(t_fo2["lease_expires_at"], exp1)

            # Advance +40s (t0+80s, past original t0+60s but before renewed t0+100s) -> still owned by remote-a.
            clock.advance(40)
            self.assertIsNone(ctrl_hub.lease_task({"worker_id": "w-local", "arch": "any"}))

            # Now remote-a goes offline and renewed bridge lease expires (t0+110s).
            clock.advance(30)
            # Local worker can immediately claim one expired task cleanly (attempts=1, not failed despite max_attempts=1!).
            local_leased = ctrl_hub.lease_task({"worker_id": "w-local", "arch": "any"})
            self.assertIsNotNone(local_leased)
            self.assertEqual(local_leased["attempts"], 1)
            local_tid = local_leased["task_id"]
            other_tid = "t-local-fallback" if local_tid == "t-failover" else "t-failover"

            # Sync with [remote-a (down), remote-b (healthy)] fails over the other task to remote-b.
            def _a_down(remote: str, req: dict[str, Any], real_call: Callable[[], tuple[int, bytes, bytes]]) -> tuple[int, bytes, bytes]:
                if remote == "remote-a":
                    return 255, b"", b"ssh: host unreachable"
                return real_call()

            rep3 = sync_all_remotes(
                ctrl_dir,
                [spec_a, spec_b],
                runner=make_local_transport_runner(interceptor=_a_down),
                clock=clock,
            )
            self.assertFalse(rep3["remotes"]["remote-a"]["ok"])
            self.assertTrue(rep3["remotes"]["remote-b"]["ok"])
            self.assertEqual(rep3["remotes"]["remote-b"]["tasks"]["pushed"], 1)
            t_other = ctrl_hub.get_task(other_tid)
            self.assertEqual(t_other["status"], "leased")
            self.assertEqual(t_other["leased_by"], "sync:remote-b")
            self.assertEqual(t_other["attempts"], 0)

            # Direct bridge-leased -> done transition when remote-b worker leases and finishes before next sync.
            leased_b = rem_b_hub.lease_task({"worker_id": "w-b", "arch": "any"})
            self.assertEqual(leased_b["task_id"], other_tid)
            rem_b_hub.complete_task({
                "worker_id": "w-b",
                "task_id": other_tid,
                "status": "done",
                "result": {"from": "remote-b"},
                "output_artifacts": [],
            })
            rep4 = sync_all_remotes(ctrl_dir, [spec_b], runner=runner, clock=clock)
            self.assertEqual(rep4["remotes"]["remote-b"]["tasks"]["pulled"], 1)
            self.assertEqual(ctrl_hub.get_task(other_tid)["status"], "done")
            self.assertEqual(ctrl_hub.get_task(other_tid)["result"], {"from": "remote-b"})

            # Already-done task is never overwritten even if remote-a recovers with a different result.
            rem_a_leased = rem_a_hub.lease_task({"worker_id": "w-a", "arch": "any"})
            if rem_a_leased and rem_a_leased["task_id"] != other_tid:
                rem_a_leased = rem_a_hub.lease_task({"worker_id": "w-a", "arch": "any"})
            if rem_a_leased and rem_a_leased["task_id"] == other_tid:
                rem_a_hub.complete_task({
                    "worker_id": "w-a",
                    "task_id": other_tid,
                    "status": "done",
                    "result": {"from": "stale-remote-a"},
                    "output_artifacts": [],
                })
            sync_all_remotes(ctrl_dir, [spec_a], runner=runner, clock=clock)
            self.assertEqual(ctrl_hub.get_task(other_tid)["result"], {"from": "remote-b"})

    def test_config_resolution_and_duplicate_remote_rejection(self) -> None:
        """CAP #3 & #8: --config sync_cmd/remote_state_dir are honored and duplicate remote names rejected."""
        import argparse
        from rsi import hub_sync

        with tempfile.TemporaryDirectory(prefix="disp-sync-cfg-") as td:
            base = Path(td)
            cfg_path = base / "rsi-config.json"
            state_dir = base / "state"
            hub_dir = base / "hub"
            cfg_path.write_text(
                json.dumps({
                    "state_dir": str(state_dir),
                    "hub_dir": str(hub_dir),
                    "remote_state_dir": "/var/tmp/custom-remote-rsi",
                    "sync_cmd": "ssh -p 2222",
                    "hub_sync_remotes": ["worker-cfg-1"],
                }),
                encoding="utf-8",
            )

            # Without CLI overrides, config values for remote_state_dir and sync_cmd are used.
            ns = argparse.Namespace(
                hub_dir=None,
                blackboard_dir=None,
                config=cfg_path,
                remote=[],
                remote_state_dir=None,
                sync_cmd=None,
            )
            r_hub, _r_bb, r_remotes, r_cmd = hub_sync._resolve_hub_and_remotes(ns)
            self.assertEqual(r_hub, hub_dir.resolve())
            self.assertEqual(r_cmd, "ssh -p 2222")
            self.assertEqual(len(r_remotes), 1)
            self.assertEqual(r_remotes[0].name, "worker-cfg-1")
            self.assertEqual(r_remotes[0].remote_state_dir, "/var/tmp/custom-remote-rsi")

            # Explicit CLI flags override config values.
            ns_cli = argparse.Namespace(
                hub_dir=None,
                blackboard_dir=None,
                config=cfg_path,
                remote=[],
                remote_state_dir="/var/tmp/cli-override",
                sync_cmd="spark-run",
            )
            _, _, r_remotes_cli, r_cmd_cli = hub_sync._resolve_hub_and_remotes(ns_cli)
            self.assertEqual(r_cmd_cli, "spark-run")
            self.assertEqual(r_remotes_cli[0].remote_state_dir, "/var/tmp/cli-override")

            # Omitting both CLI and config falls back to DEFAULT_* constants.
            ns_def = argparse.Namespace(
                hub_dir=hub_dir,
                blackboard_dir=None,
                config=None,
                remote=["worker-def"],
                remote_state_dir=None,
                sync_cmd=None,
            )
            _, _, r_remotes_def, r_cmd_def = hub_sync._resolve_hub_and_remotes(ns_def)
            self.assertEqual(r_cmd_def, DEFAULT_SYNC_CMD)
            self.assertEqual(r_remotes_def[0].remote_state_dir, DEFAULT_REMOTE_STATE_DIR)

            # Duplicate remote names rejected in both _resolve_hub_and_remotes and sync_all_remotes.
            ns_dup = argparse.Namespace(
                hub_dir=hub_dir,
                blackboard_dir=None,
                config=None,
                remote=["dup-host", "dup-host"],
                remote_state_dir=None,
                sync_cmd=None,
            )
            with self.assertRaises(ValueError):
                hub_sync._resolve_hub_and_remotes(ns_dup)
            with self.assertRaises(ValueError):
                sync_all_remotes(
                    hub_dir,
                    [RemoteSpec("dup-host", str(base / "r1")), RemoteSpec("dup-host", str(base / "r2"))],
                    runner=make_local_transport_runner(),
                )

    def test_transport_error_aborts_remote_while_rpc_error_rejects_single_object(self) -> None:
        """CAP #4: SyncTransportError aborts mid-get_blob/put_blob with ok=False; SyncRpcError isolates per object."""
        clock = FakeClock()
        with tempfile.TemporaryDirectory(prefix="disp-sync-err-") as td:
            base = Path(td)
            ctrl_dir = base / "ctrl"
            rem_a_dir = base / "rem-a"
            rem_b_dir = base / "rem-b"
            ctrl_hub = HubState(ctrl_dir, clock=clock)
            rem_a = HubState(rem_a_dir, clock=clock)
            rem_b = HubState(rem_b_dir, clock=clock)

            b1 = b'{"blob": 1}\n'
            b2 = b'{"blob": 2}\n'
            b3 = b'{"blob": 3}\n'
            s1, s2, s3 = (hashlib.sha256(x).hexdigest() for x in (b1, b2, b3))
            rem_a.put_artifact(s1, b1, kind="receipt", producer="rem-a")
            rem_a.put_artifact(s2, b2, kind="receipt", producer="rem-a")
            rem_b.put_artifact(s3, b3, kind="receipt", producer="rem-b")

            # A. Mid-get_blob transport disconnect aborts rem-a immediately (does not loop remaining blobs)
            #    while rem-b still succeeds.
            seen_get_blobs: list[str] = []

            def _mid_get_transport_fail(
                remote: str,
                req: dict[str, Any],
                real_call: Callable[[], tuple[int, bytes, bytes]],
            ) -> tuple[int, bytes, bytes]:
                if remote == "rem-a" and req.get("op") == "get_blob":
                    seen_get_blobs.append(str(req.get("sha256")))
                    return 255, b"", b"ssh: broken pipe mid-transfer"
                return real_call()

            targets = [
                RemoteSpec(name="rem-a", remote_state_dir=str(rem_a_dir)),
                RemoteSpec(name="rem-b", remote_state_dir=str(rem_b_dir)),
            ]
            rep_tr = sync_all_remotes(
                ctrl_dir,
                targets,
                runner=make_local_transport_runner(interceptor=_mid_get_transport_fail),
                clock=clock,
            )
            self.assertFalse(rep_tr["remotes"]["rem-a"]["ok"])
            self.assertEqual(rep_tr["remotes"]["rem-a"]["status"], "error")
            self.assertIn("broken pipe", rep_tr["remotes"]["rem-a"]["error"])
            self.assertEqual(len(seen_get_blobs), 1)
            self.assertTrue(rep_tr["remotes"]["rem-b"]["ok"])
            self.assertTrue(ctrl_hub.artifact_exists(s3))

            # B. Per-object framed SyncRpcError rejects only s1 and still pulls s2 with ok=True.
            def _single_rpc_error(
                remote: str,
                req: dict[str, Any],
                real_call: Callable[[], tuple[int, bytes, bytes]],
            ) -> tuple[int, bytes, bytes]:
                if remote == "rem-a" and req.get("op") == "get_blob" and req.get("sha256") == s1:
                    framed = (RESPONSE_MARKER + json.dumps({"ok": False, "error": "remote_cas_corruption"}) + "\n").encode("utf-8")
                    return 0, framed, b""
                return real_call()

            rep_rpc = sync_all_remotes(
                ctrl_dir,
                [targets[0]],
                runner=make_local_transport_runner(interceptor=_single_rpc_error),
                clock=clock,
            )
            self.assertTrue(rep_rpc["remotes"]["rem-a"]["ok"])
            self.assertEqual(rep_rpc["remotes"]["rem-a"]["cas"]["rejected"], 1)
            self.assertEqual(rep_rpc["remotes"]["rem-a"]["cas"]["pulled"], 1)
            self.assertFalse(ctrl_hub.artifact_exists(s1))
            self.assertTrue(ctrl_hub.artifact_exists(s2))

            # C. Mid-put_blob transport timeout aborts rem-a with ok=False.
            c_blob = b'{"ctrl_out": 1}\n'
            c_sha = hashlib.sha256(c_blob).hexdigest()
            ctrl_hub.put_artifact(c_sha, c_blob, kind="receipt", producer="ctrl")

            def _mid_put_timeout(
                remote: str,
                req: dict[str, Any],
                real_call: Callable[[], tuple[int, bytes, bytes]],
            ) -> tuple[int, bytes, bytes]:
                if remote == "rem-a" and req.get("op") == "put_blob":
                    raise subprocess.TimeoutExpired(cmd=["spark-run", remote], timeout=5.0)
                return real_call()

            rep_put = sync_all_remotes(
                ctrl_dir,
                [targets[0]],
                runner=make_local_transport_runner(interceptor=_mid_put_timeout),
                clock=clock,
            )
            self.assertFalse(rep_put["remotes"]["rem-a"]["ok"])
            self.assertIn("timed out", rep_put["remotes"]["rem-a"]["error"])

    def test_blackboard_mixed_utc_formats_and_tiebreak_claim_release_order(self) -> None:
        """CAP #6: mixed Z vs .ffffffZ timestamps normalize on both local and remote merges, preserving claim/release order."""
        clock = FakeClock()
        with tempfile.TemporaryDirectory(prefix="disp-sync-bb-ts-") as td:
            base = Path(td)
            ctrl_dir = base / "ctrl"
            rem_dir = base / "rem"
            ctrl_dir.mkdir()
            rem_dir.mkdir()

            # Write raw JSONL with mixed second-precision Z, microsecond .ffffffZ, and +00:00 offsets.
            ctrl_seed = [
                {
                    "id": "bb-claim-c",
                    "ts": "2026-07-01T12:00:00Z",
                    "kind": "claim",
                    "author": "agent-1",
                    "track": "t",
                    "topic": "topic-mixed",
                    "summary": "claim before half-second release",
                    "artifact_sha": None,
                    "expires_at": "2026-07-01T13:00:00Z",
                    "tags": [],
                    "meta": {},
                },
                {
                    "id": "bb-rel-c",
                    "ts": "2026-07-01T12:01:00.250000Z",
                    "kind": "release",
                    "author": "agent-2",
                    "track": "t",
                    "topic": "topic-rev",
                    "summary": "release after remote Z claim",
                    "artifact_sha": None,
                    "expires_at": None,
                    "tags": [],
                    "meta": {},
                },
                {
                    "id": "bb-tie-b",
                    "ts": "2026-07-01T12:02:00+00:00",
                    "kind": "finding",
                    "author": "agent-1",
                    "track": "t",
                    "topic": "tie",
                    "summary": "tie b",
                    "artifact_sha": None,
                    "expires_at": None,
                    "tags": [],
                    "meta": {},
                },
            ]
            rem_seed = [
                {
                    "id": "bb-rel-r",
                    "ts": "2026-07-01T12:00:00.500000Z",
                    "kind": "release",
                    "author": "agent-1",
                    "track": "t",
                    "topic": "topic-mixed",
                    "summary": "release at +0.5s",
                    "artifact_sha": None,
                    "expires_at": None,
                    "tags": [],
                    "meta": {},
                },
                {
                    "id": "bb-claim-r",
                    "ts": "2026-07-01T12:01:00Z",
                    "kind": "claim",
                    "author": "agent-2",
                    "track": "t",
                    "topic": "topic-rev",
                    "summary": "remote claim at whole second",
                    "artifact_sha": None,
                    "expires_at": "2026-07-01T13:00:00Z",
                    "tags": [],
                    "meta": {},
                },
                {
                    "id": "bb-tie-a",
                    "ts": "2026-07-01T12:02:00.000000Z",
                    "kind": "finding",
                    "author": "agent-2",
                    "track": "t",
                    "topic": "tie",
                    "summary": "tie a",
                    "artifact_sha": None,
                    "expires_at": None,
                    "tags": [],
                    "meta": {},
                },
            ]
            (ctrl_dir / "blackboard.jsonl").write_text(
                "".join(json.dumps(r) + "\n" for r in ctrl_seed), encoding="utf-8"
            )
            (rem_dir / "blackboard.jsonl").write_text(
                "".join(json.dumps(r) + "\n" for r in rem_seed), encoding="utf-8"
            )

            rep = sync_all_remotes(
                ctrl_dir,
                [RemoteSpec(name="worker-ts", remote_state_dir=str(rem_dir))],
                runner=make_local_transport_runner(),
                clock=clock,
            )
            self.assertTrue(rep["remotes"]["worker-ts"]["ok"])

            expected_order = ["bb-claim-c", "bb-rel-r", "bb-claim-r", "bb-rel-c", "bb-tie-a", "bb-tie-b"]
            ctrl_rows = read_jsonl(ctrl_dir / "blackboard.jsonl")
            rem_rows = read_jsonl(rem_dir / "blackboard.jsonl")
            self.assertEqual([r["id"] for r in ctrl_rows], expected_order)
            self.assertEqual([r["id"] for r in rem_rows], expected_order)
            for row in ctrl_rows + rem_rows:
                self.assertRegex(row["ts"], r"\A\d{4}-\d{2}-\d{2}T\d{2}:\d{2}:\d{2}\.\d{6}Z\Z")

            check_now = dt.datetime(2026, 7, 1, 12, 10, 0, tzinfo=dt.timezone.utc)
            self.assertEqual(read_blackboard_view(ctrl_dir, now=check_now)["active_claims"], [])
            self.assertEqual(read_blackboard_view(rem_dir, now=check_now)["active_claims"], [])

    def test_malformed_remote_task_isolation_scoped_accepted_ids_and_report_ts(self) -> None:
        """Finding #7 & #8: malformed remote tasks are isolated individually, accepted_task_ids is scoped, report ts is write-time."""
        clock = FakeClock()
        with tempfile.TemporaryDirectory(prefix="disp-sync-iso-") as td:
            base = Path(td)
            ctrl_dir = base / "ctrl"
            rem_dir = base / "rem"
            ctrl_hub = HubState(ctrl_dir, clock=clock)
            HubState(rem_dir, clock=clock)

            ctrl_hub.enqueue_task({"task_id": "t-good", "kind": "noop_echo", "arch": "any", "payload": {}})
            ctrl_hub.enqueue_task({"task_id": "t-push-ok", "kind": "noop_echo", "arch": "aarch64", "payload": {}})
            ctrl_hub.enqueue_task({"task_id": "t-unpushed", "kind": "noop_echo", "arch": "x86_64", "payload": {}})

            def _malformed_interceptor(
                remote: str,
                req: dict[str, Any],
                real_call: Callable[[], tuple[int, bytes, bytes]],
            ) -> tuple[int, bytes, bytes]:
                rc, out_b, err_b = real_call()
                obj = parse_remote_response(out_b)
                if req.get("op") == "snapshot":
                    obj["host_arch"] = "aarch64"
                    obj["tasks"].update({
                        "t-bad-cb": {
                            "task_id": "t-bad-cb",
                            "kind": "noop_echo",
                            "status": "done",
                            "completed_by": "bad\x00worker",
                            "output_artifacts": [],
                        },
                        "t-bad-att": {
                            "task_id": "t-bad-att",
                            "kind": "noop_echo",
                            "status": "done",
                            "attempts": "not-an-int",
                            "output_artifacts": [],
                        },
                        "t-bad-ts": {
                            "task_id": "t-bad-ts",
                            "kind": "noop_echo",
                            "status": "leased",
                            "leased_by": "w-1",
                            "lease_expires_at": "not-a-timestamp",
                        },
                        "t-bad-err": {
                            "task_id": "t-bad-err",
                            "kind": "noop_echo",
                            "status": "failed",
                            "error": "E" * 20000,
                        },
                        "t-bad-lb": {
                            "task_id": "t-bad-lb",
                            "kind": "noop_echo",
                            "status": "leased",
                            "leased_by": "../escape",
                            "lease_expires_at": "2026-07-01T13:00:00Z",
                        },
                        "t-good": {
                            "task_id": "t-good",
                            "kind": "noop_echo",
                            "status": "done",
                            "completed_by": "w-good",
                            "completed_at": "2026-07-01T12:00:01Z",
                            "updated_at": "2026-07-01T12:00:01Z",
                            "attempts": 1,
                            "result": {"ok": True},
                            "output_artifacts": [],
                        },
                    })
                elif req.get("op") == "push_state":
                    clock.advance(17)
                    obj["accepted_task_ids"] = ["t-push-ok", "t-unpushed", "t-phantom"]
                return rc, (RESPONSE_MARKER + json.dumps(obj) + "\n").encode("utf-8"), err_b

            target = RemoteSpec(name="worker-iso", remote_state_dir=str(rem_dir), arch="aarch64")
            rep = sync_all_remotes(
                ctrl_dir,
                [target],
                runner=make_local_transport_runner(interceptor=_malformed_interceptor),
                clock=clock,
            )
            r = rep["remotes"]["worker-iso"]
            self.assertTrue(r["ok"])
            self.assertGreaterEqual(r["tasks"]["rejected"], 5)
            self.assertEqual(ctrl_hub.get_task("t-good")["status"], "done")
            self.assertEqual(ctrl_hub.get_task("t-good")["completed_by"], "w-good")

            # accepted_task_ids intersection: only actually-pushed t-push-ok is bridge-leased; t-unpushed stays pending.
            self.assertEqual(ctrl_hub.get_task("t-push-ok")["status"], "leased")
            self.assertEqual(ctrl_hub.get_task("t-push-ok")["leased_by"], "sync:worker-iso")
            self.assertEqual(ctrl_hub.get_task("t-unpushed")["status"], "pending")

            # report["ts"] reflects completion/write time (t0+17s), not start time (t0).
            self.assertEqual(rep["ts"], "2026-07-01T12:00:17.000000Z")

    def test_cli_once_and_strict_mode(self) -> None:
        from contextlib import redirect_stdout
        import io
        from rsi import hub_sync

        prev_int = signal.getsignal(signal.SIGINT)
        prev_term = signal.getsignal(signal.SIGTERM)
        try:
            with tempfile.TemporaryDirectory(prefix="disp-sync-cli-") as td:
                base = Path(td)
                ctrl_dir = base / "ctrl"
                rem_dir = base / "rem"
                HubState(rem_dir)

                buf = io.StringIO()
                with redirect_stdout(buf):
                    rc = hub_sync.main([
                        "--hub-dir", str(ctrl_dir),
                        "--remote", "worker-cli",
                        "--remote-state-dir", str(rem_dir),
                        "--sync-cmd", "nonexistent-sync-wrapper-cmd-xyz",
                        "--timeout", "5",
                        "--max-bytes", "65536",
                        "--once",
                    ])
                self.assertEqual(rc, 0)
                parsed = json.loads(buf.getvalue())
                self.assertEqual(parsed["totals"]["remotes_error"], 1)
                self.assertTrue((ctrl_dir / "hub_sync_status.json").is_file())
                self.assertEqual(signal.getsignal(signal.SIGINT), prev_int)
                self.assertEqual(signal.getsignal(signal.SIGTERM), prev_term)

                buf2 = io.StringIO()
                with redirect_stdout(buf2):
                    rc_strict = hub_sync.main([
                        "--hub-dir", str(ctrl_dir),
                        "--remote", "worker-cli",
                        "--remote-state-dir", str(rem_dir),
                        "--sync-cmd", "nonexistent-sync-wrapper-cmd-xyz",
                        "--timeout", "5",
                        "--once",
                        "--strict",
                    ])
                self.assertEqual(rc_strict, 1)
                self.assertEqual(signal.getsignal(signal.SIGINT), prev_int)
                self.assertEqual(signal.getsignal(signal.SIGTERM), prev_term)
        finally:
            signal.signal(signal.SIGINT, prev_int)
            signal.signal(signal.SIGTERM, prev_term)


if __name__ == "__main__":
    unittest.main()
