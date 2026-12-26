#!/usr/bin/env python
"""Standalone deterministic test suite for Shared Blackboard, CAS Hub, and Worker."""

from __future__ import annotations

import datetime as dt
import hashlib
import http.client
import io
import ipaddress
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import threading
import unittest
from contextlib import redirect_stdout
from urllib.error import HTTPError
from urllib.request import Request, urlopen

ROOT = Path(__file__).resolve().parents[2]
if str(ROOT / "scripts") not in sys.path:
    sys.path.insert(0, str(ROOT / "scripts"))

from rsi import blackboard
from rsi.blackboard import (
    MAX_RECORD_BYTES,
    PayloadTooLargeError,
    claim_topic,
    ensure_safe_state_dir,
    post_record,
    prune_blackboard,
    read_blackboard_view,
    reduce_blackboard,
    release_claim,
)
from rsi.hub import (
    create_hub_server,
    load_hub_token,
    validate_bind_host,
)
from rsi.worker import (
    HubClient,
    LocalCASCache,
    Worker,
)


class FakeClock:
    def __init__(self, start: dt.datetime | None = None) -> None:
        self.current = start or dt.datetime(2026, 6, 1, 12, 0, 0, tzinfo=dt.timezone.utc)

    def __call__(self) -> dt.datetime:
        return self.current

    def advance(self, seconds: float) -> dt.datetime:
        self.current = self.current + dt.timedelta(seconds=seconds)
        return self.current


class _RunningHub:
    def __init__(
        self,
        state_dir: Path,
        *,
        token: str | None = None,
        max_artifact_bytes: int = 64 * 1024 * 1024,
        clock: FakeClock | None = None,
    ) -> None:
        self.server, self.state = create_hub_server(
            state_dir,
            host="127.0.0.1",
            port=0,
            token=token,
            max_artifact_bytes=max_artifact_bytes,
            clock=clock,
        )
        self.port = self.server.server_address[1]
        self.base_url = f"http://127.0.0.1:{self.port}"
        self._thread = threading.Thread(
            target=self.server.serve_forever,
            kwargs={"poll_interval": 0.01},
            daemon=True,
        )

    def __enter__(self) -> _RunningHub:
        self._thread.start()
        return self

    def __exit__(self, *_exc: object) -> None:
        self.server.shutdown()
        self.server.server_close()
        self._thread.join(timeout=3.0)


def _raw_request(
    port: int,
    method: str,
    path: str,
    *,
    body: bytes | None = None,
    headers: dict[str, str] | None = None,
) -> tuple[int, dict[str, str], bytes]:
    conn = http.client.HTTPConnection("127.0.0.1", port, timeout=10)
    try:
        hdrs = dict(headers or {})
        if body is not None and "Content-Length" not in hdrs:
            hdrs["Content-Length"] = str(len(body))
        conn.request(method, path, body=body, headers=hdrs)
        resp = conn.getresponse()
        data = resp.read()
        resp_hdrs = {k.lower(): v for k, v in resp.getheaders()}
        return resp.status, resp_hdrs, data
    finally:
        conn.close()


class BlackboardTests(unittest.TestCase):
    def test_post_claim_release_ttl_and_filters(self) -> None:
        t0 = dt.datetime(2026, 6, 1, 10, 0, 0, tzinfo=dt.timezone.utc)
        t_mid = t0 + dt.timedelta(seconds=30)
        t_exp = t0 + dt.timedelta(seconds=90)

        with tempfile.TemporaryDirectory(prefix="disp-rsi-bb-") as td:
            state = Path(td) / "state"
            c1 = post_record(
                state,
                kind="claim",
                author="agent-a",
                track="h1",
                topic="assoc-scan",
                summary="working on bucket scan",
                ttl_s=60,
                tags=["opt", "frontend"],
                ts=t0,
            )
            c2 = post_record(
                state,
                kind="claim",
                author="agent-b",
                track="h2",
                topic="wire-superopt",
                summary="searching unary rules",
                ttl_s=300,
                tags=["wire"],
                ts=t0,
            )
            f1 = post_record(
                state,
                kind="finding",
                author="agent-a",
                track="h1",
                topic="assoc-scan",
                summary="dedup cuts 40% rows",
                artifact_sha="a" * 64,
                tags=["opt"],
                ts=t_mid,
            )
            post_record(
                state,
                kind="tool",
                author="agent-b",
                track="h2",
                topic="wire-superopt",
                summary="published verifier helper",
                tags=["wire"],
                ts=t_mid,
            )
            post_record(
                state,
                kind="alert",
                author="watchdog",
                track="ops",
                topic="memory",
                summary="approaching 80% cap",
                tags=["ops"],
                ts=t_exp,
            )

            v_mid = read_blackboard_view(state, now=t_mid)
            self.assertEqual({c["id"] for c in v_mid["active_claims"]}, {c1["id"], c2["id"]})
            self.assertEqual(len(v_mid["findings"]), 1)
            self.assertEqual(len(v_mid["tools"]), 1)
            self.assertEqual(len(v_mid["alerts"]), 1)

            # After t_exp (90s), c1 (60s TTL) has expired while c2 (300s TTL) remains active.
            v_exp = read_blackboard_view(state, now=t_exp)
            self.assertEqual([c["id"] for c in v_exp["active_claims"]], [c2["id"]])

            # Explicitly release c2 -> active claims drops to empty.
            release_claim(state, author="agent-b", topic="wire-superopt", claim_id=c2["id"])
            v_rel = read_blackboard_view(state, now=t_exp)
            self.assertEqual(v_rel["active_claims"], [])

            # Filter by topic, tag, track, and since.
            v_topic = read_blackboard_view(state, now=t_exp, topic="assoc-scan")
            self.assertEqual([r["id"] for r in v_topic["findings"]], [f1["id"]])
            self.assertEqual(v_topic["tools"], [])

            v_tag = read_blackboard_view(state, now=t_exp, tag="wire")
            self.assertEqual(len(v_tag["tools"]), 1)
            self.assertEqual(v_tag["findings"], [])

            v_since = read_blackboard_view(state, now=t_exp, since=t_exp)
            self.assertEqual(len(v_since["alerts"]), 1)
            self.assertEqual(v_since["findings"], [])

            # Prune removes expired/released claims and retains active claim + recent entries.
            c3 = claim_topic(state, author="agent-c", topic="fresh-claim", ttl_s=600)
            pruned = prune_blackboard(state, now=dt.datetime.now(dt.timezone.utc), keep_days=30)
            self.assertGreaterEqual(pruned["removed"], 2)
            v_after = read_blackboard_view(state, now=dt.datetime.now(dt.timezone.utc))
            self.assertEqual([c["id"] for c in v_after["active_claims"]], [c3["id"]])

    def test_oversized_payload_and_path_guards(self) -> None:
        with tempfile.TemporaryDirectory(prefix="disp-rsi-bb-guard-") as td:
            state = Path(td) / "state"
            with self.assertRaises(PayloadTooLargeError):
                post_record(
                    state,
                    kind="finding",
                    author="agent-a",
                    topic="huge",
                    summary="x" * (MAX_RECORD_BYTES + 128),
                )
            # Reducer also drops any oversized raw record defensively.
            reduced = reduce_blackboard(
                [{"kind": "finding", "author": "a", "topic": "t", "summary": "x" * (MAX_RECORD_BYTES + 10)}],
                now="2026-06-01T12:00:00Z",
            )
            self.assertEqual(reduced["total_records"], 0)

        with self.assertRaises(ValueError):
            ensure_safe_state_dir(Path("relative/state"))
        with self.assertRaises(ValueError):
            ensure_safe_state_dir(ROOT / ".disp-cache" / "rsi-bb")
        with self.assertRaises(ValueError):
            ensure_safe_state_dir(Path.home() / ".t3" / "userdata" / "rsi-bb")

    def test_concurrent_locked_appends_and_cli(self) -> None:
        with tempfile.TemporaryDirectory(prefix="disp-rsi-bb-conc-") as td:
            state = Path(td) / "state"
            errors: list[Exception] = []

            def _worker(idx: int) -> None:
                try:
                    for j in range(5):
                        post_record(
                            state,
                            kind="finding",
                            author=f"agent-{idx}",
                            track="conc",
                            topic=f"t-{idx}",
                            summary=f"msg-{idx}-{j}",
                            tags=["conc"],
                        )
                except Exception as exc:
                    errors.append(exc)

            threads = [threading.Thread(target=_worker, args=(i,)) for i in range(6)]
            for th in threads:
                th.start()
            for th in threads:
                th.join()

            self.assertEqual(errors, [])
            view = read_blackboard_view(state)
            self.assertEqual(len(view["findings"]), 30)

            # Exercise CLI subcommands cleanly.
            buf = io.StringIO()
            with redirect_stdout(buf):
                rc = blackboard.main([
                    "--state-dir", str(state),
                    "claim", "--author", "cli-agent", "--topic", "cli-topic", "--ttl-s", "120",
                ])
            self.assertEqual(rc, 0)
            claimed = json.loads(buf.getvalue())
            self.assertEqual(claimed["kind"], "claim")

            buf = io.StringIO()
            with redirect_stdout(buf):
                rc = blackboard.main(["--state-dir", str(state), "list", "--topic", "cli-topic"])
            self.assertEqual(rc, 0)
            listed = json.loads(buf.getvalue())
            self.assertEqual(len(listed["active_claims"]), 1)

            buf = io.StringIO()
            with redirect_stdout(buf):
                rc = blackboard.main([
                    "--state-dir", str(state),
                    "release", "--author", "cli-agent", "--topic", "cli-topic", "--claim-id", claimed["id"],
                ])
            self.assertEqual(rc, 0)
            self.assertEqual(read_blackboard_view(state, topic="cli-topic")["active_claims"], [])


class HubCASTests(unittest.TestCase):
    def test_cas_upload_verify_idempotent_traversal_and_size_cap(self) -> None:
        with tempfile.TemporaryDirectory(prefix="disp-rsi-cas-") as td:
            state = Path(td) / "state"
            with _RunningHub(state, max_artifact_bytes=1024) as hub:
                payload = b"verified-wire-rule-payload\n"
                sha = hashlib.sha256(payload).hexdigest()

                # First upload -> 201 Created.
                st, hdrs, raw = _raw_request(
                    hub.port,
                    "PUT",
                    f"/api/artifacts/{sha}",
                    body=payload,
                    headers={
                        "X-Artifact-Kind": "wire_rule",
                        "X-Artifact-Producer": "worker-1",
                        "X-Artifact-Task-Id": "task-1",
                        "X-Artifact-Verified-By": "unit-test",
                        "X-Artifact-Meta": json.dumps({"rules": 7}),
                    },
                )
                self.assertEqual(st, 201)
                meta = json.loads(raw.decode())
                self.assertEqual(meta["sha256"], sha)
                self.assertEqual(meta["kind"], "wire_rule")
                self.assertEqual(meta["size"], len(payload))
                self.assertEqual(meta["meta"], {"rules": 7})

                # Idempotent re-upload -> 200 OK, original metadata immutable.
                st2, hdrs2, raw2 = _raw_request(
                    hub.port,
                    "PUT",
                    f"/api/artifacts/{sha}",
                    body=payload,
                    headers={"X-Artifact-Kind": "wire_rule", "X-Artifact-Producer": "worker-2"},
                )
                self.assertEqual(st2, 200)
                self.assertEqual(hdrs2.get("x-artifact-existed"), "1")
                self.assertEqual(json.loads(raw2.decode())["producer"], "worker-1")

                # SHA-256 mismatch -> 400 Bad Request.
                st_bad, _, raw_bad = _raw_request(
                    hub.port,
                    "PUT",
                    f"/api/artifacts/{sha}",
                    body=b"tampered-bytes",
                    headers={"X-Artifact-Kind": "wire_rule"},
                )
                self.assertEqual(st_bad, 400)
                self.assertEqual(json.loads(raw_bad.decode())["error"], "sha256_mismatch")

                # Size cap -> 413 Payload Too Large.
                oversized = b"z" * 2048
                over_sha = hashlib.sha256(oversized).hexdigest()
                st_big, _, _ = _raw_request(
                    hub.port,
                    "PUT",
                    f"/api/artifacts/{over_sha}",
                    body=oversized,
                    headers={"X-Artifact-Kind": "receipt"},
                )
                self.assertEqual(st_big, 413)

                # Path traversal, uppercase hex, wrong length -> 400 Bad Request.
                bad_paths = [
                    "/api/artifacts/../../etc/passwd",
                    "/api/artifacts/..%2F..%2Fhub-queue.json",
                    f"/api/artifacts/{sha.upper()}",
                    "/api/artifacts/deadbeef",
                    f"/api/artifacts/{sha.upper()}/meta",
                ]
                for bp in bad_paths:
                    st_t, _, _ = _raw_request(hub.port, "GET", bp)
                    self.assertEqual(st_t, 400, f"expected 400 for GET {bp}")
                st_put_trav, _, _ = _raw_request(
                    hub.port,
                    "PUT",
                    "/api/artifacts/..%2Fevil",
                    body=b"x",
                    headers={"X-Artifact-Kind": "receipt"},
                )
                self.assertEqual(st_put_trav, 400)

                # Download verified bytes + headers.
                st_dl, hdrs_dl, got_bytes = _raw_request(hub.port, "GET", f"/api/artifacts/{sha}")
                self.assertEqual(st_dl, 200)
                self.assertEqual(got_bytes, payload)
                self.assertEqual(hdrs_dl.get("x-artifact-sha256"), sha)
                self.assertEqual(hdrs_dl.get("content-type"), "application/octet-stream")

                # Metadata & list endpoints.
                st_m, _, raw_m = _raw_request(hub.port, "GET", f"/api/artifacts/{sha}/meta")
                self.assertEqual(st_m, 200)
                self.assertEqual(json.loads(raw_m.decode())["sha256"], sha)

                st_l, _, raw_l = _raw_request(hub.port, "GET", "/api/artifacts?kind=wire_rule&limit=10")
                self.assertEqual(st_l, 200)
                listed = json.loads(raw_l.decode())
                self.assertEqual(listed["count"], 1)
                self.assertEqual(listed["artifacts"][0]["sha256"], sha)

                # Missing valid sha -> 404.
                st_404, _, _ = _raw_request(hub.port, "GET", f"/api/artifacts/{'0' * 64}")
                self.assertEqual(st_404, 404)


class HubQueueLeaseAndAuthTests(unittest.TestCase):
    def test_priority_capability_arch_gpu_and_lease_reclaim(self) -> None:
        clock = FakeClock()
        with tempfile.TemporaryDirectory(prefix="disp-rsi-queue-") as td:
            state = Path(td) / "state"
            with _RunningHub(state, clock=clock) as hub:
                client = HubClient(hub.base_url)

                client.enqueue_task({
                    "task_id": "t-low",
                    "kind": "noop_echo",
                    "arch": "any",
                    "priority": 1,
                    "lease_s": 60,
                    "max_attempts": 2,
                })
                client.enqueue_task({
                    "task_id": "t-high",
                    "kind": "noop_echo",
                    "arch": "any",
                    "priority": 10,
                    "lease_s": 30,
                    "max_attempts": 2,
                })
                client.enqueue_task({
                    "task_id": "t-gpu-arm",
                    "kind": "wire_discover",
                    "arch": "aarch64",
                    "requires_gpu": True,
                    "priority": 50,
                    "lease_s": 60,
                    "max_attempts": 1,
                })

                # x86_64 non-GPU worker cannot take t-gpu-arm; gets t-high before t-low.
                w_x86 = {"worker_id": "w-x86", "host": "host-x", "arch": "x86_64", "cores": 4, "gpu": False, "capabilities": ["noop_echo", "wire_discover"]}
                leased1 = client.lease_task(w_x86)
                self.assertIsNotNone(leased1)
                self.assertEqual(leased1["task_id"], "t-high")
                self.assertEqual(leased1["attempts"], 1)

                # aarch64 non-GPU still cannot take requires_gpu task; gets t-low.
                w_arm_cpu = {"worker_id": "w-arm-cpu", "host": "host-a", "arch": "aarch64", "cores": 8, "gpu": False, "capabilities": ["noop_echo", "wire_discover"]}
                leased2 = client.lease_task(w_arm_cpu)
                self.assertIsNotNone(leased2)
                self.assertEqual(leased2["task_id"], "t-low")

                # aarch64 GPU worker gets t-gpu-arm.
                w_arm_gpu = {"worker_id": "w-arm-gpu", "host": "host-g", "arch": "aarch64", "cores": 8, "gpu": True, "capabilities": ["wire_discover"]}
                leased3 = client.lease_task(w_arm_gpu)
                self.assertIsNotNone(leased3)
                self.assertEqual(leased3["task_id"], "t-gpu-arm")

                # Heartbeat by w-x86 at +20s extends lease to +50s.
                clock.advance(20)
                hb = client.heartbeat("w-x86", "t-high")
                self.assertEqual(hb["leased_by"], "w-x86")

                # Wrong worker heartbeat -> 409 Conflict.
                with self.assertRaises(HTTPError) as ctx:
                    client.heartbeat("w-arm-cpu", "t-high")
                self.assertEqual(ctx.exception.code, 409)
                ctx.exception.close()

                # Advance +35s (now +55s from start): t-high expired (50s), t-low still valid (60s).
                clock.advance(35)
                # Lost-lease heartbeat & complete by w-x86 rejected with 409!
                with self.assertRaises(HTTPError) as ctx:
                    client.heartbeat("w-x86", "t-high")
                self.assertEqual(ctx.exception.code, 409)
                ctx.exception.close()

                with self.assertRaises(HTTPError) as ctx:
                    client.complete_task("w-x86", "t-high", status="done")
                self.assertEqual(ctx.exception.code, 409)
                ctx.exception.close()

                # t-high was automatically requeued (attempts=1 < max_attempts=2) and leased by w-arm-cpu.
                re_leased = client.lease_task(w_arm_cpu)
                self.assertIsNotNone(re_leased)
                self.assertEqual(re_leased["task_id"], "t-high")
                self.assertEqual(re_leased["attempts"], 2)

                # Completing with nonexistent output_artifacts rejected (400) while keeping lease!
                fake_sha = "f" * 64
                with self.assertRaises(HTTPError) as ctx:
                    client.complete_task("w-arm-cpu", "t-high", status="done", output_artifacts=[fake_sha])
                self.assertEqual(ctx.exception.code, 400)
                ctx.exception.close()

                # Upload real artifact and complete cleanly.
                art = client.upload_artifact(b'{"ok":true}\n', kind="receipt", producer="w-arm-cpu", task_id="t-high")
                done = client.complete_task("w-arm-cpu", "t-high", status="done", output_artifacts=[art["sha256"]])
                self.assertEqual(done["status"], "done")

                # Advance past t-gpu-arm lease (max_attempts=1) -> transitions to failed.
                clock.advance(100)
                status = client.status()
                self.assertEqual(status["queue_counts"]["failed"], 1)
                self.assertEqual(status["queue_counts"]["done"], 1)

    def test_bind_safety_and_bearer_auth(self) -> None:
        for bad_host in ("0.0.0.0", "::", "", "*", "192.0.2.1", "example.com"):
            with self.assertRaises(ValueError, msg=f"expected refusal for {bad_host!r}"):
                validate_bind_host(bad_host)

        self.assertEqual(validate_bind_host("127.0.0.1"), "127.0.0.1")
        self.assertEqual(validate_bind_host("localhost"), "127.0.0.1")
        self.assertEqual(validate_bind_host("::1"), "::1")
        # Construct RFC 6598 CGNAT test address without literal IPv4 text.
        cgnat_test = str(ipaddress.IPv4Address(0x64400001))
        self.assertEqual(validate_bind_host(cgnat_test), cgnat_test)

        with tempfile.TemporaryDirectory(prefix="disp-rsi-auth-") as td:
            state = Path(td) / "state"
            tok_file = Path(td) / "hub.token"
            tok_file.write_text("secret-session-token-xyz\n", encoding="utf-8")
            loaded = load_hub_token(token_file=tok_file)
            self.assertEqual(loaded, "secret-session-token-xyz")

            with self.assertRaises(ValueError):
                create_hub_server(state, host="0.0.0.0", port=0)
            with self.assertRaises(ValueError):
                create_hub_server(state, host="::", port=0)

            with _RunningHub(state, token=loaded) as hub:
                # Health & status remain readable without auth.
                with urlopen(f"{hub.base_url}/api/health") as r:
                    self.assertEqual(r.status, 200)
                    self.assertTrue(json.loads(r.read().decode())["ok"])
                with urlopen(f"{hub.base_url}/api/status") as r:
                    self.assertEqual(r.status, 200)
                    self.assertTrue(json.loads(r.read().decode())["ok"])

                # Unauthenticated writes rejected with 401.
                payload = b"auth-artifact"
                sha = hashlib.sha256(payload).hexdigest()
                st_put, _, _ = _raw_request(
                    hub.port,
                    "PUT",
                    f"/api/artifacts/{sha}",
                    body=payload,
                    headers={"X-Artifact-Kind": "receipt"},
                )
                self.assertEqual(st_put, 401)

                st_post_bad, _, _ = _raw_request(
                    hub.port,
                    "POST",
                    "/api/tasks/enqueue",
                    body=json.dumps({"kind": "noop_echo"}).encode(),
                    headers={"Content-Type": "application/json", "Authorization": "Bearer wrong-token"},
                )
                self.assertEqual(st_post_bad, 401)

                st_bb, _, _ = _raw_request(
                    hub.port,
                    "POST",
                    "/api/blackboard",
                    body=json.dumps({"kind": "finding", "author": "a", "topic": "t"}).encode(),
                    headers={"Content-Type": "application/json"},
                )
                self.assertEqual(st_bb, 401)

                # Authenticated client succeeds.
                authed = HubClient(hub.base_url, token=loaded)
                meta = authed.upload_artifact(payload, kind="receipt", producer="auth-tester")
                self.assertEqual(meta["sha256"], sha)
                t = authed.enqueue_task({"task_id": "t-auth", "kind": "noop_echo"})
                self.assertEqual(t["task_id"], "t-auth")


class EndToEndWorkerPropagationTests(unittest.TestCase):
    def test_two_worker_artifact_propagation_and_blackboard(self) -> None:
        token = "e2e-ephemeral-token"
        with tempfile.TemporaryDirectory(prefix="disp-rsi-e2e-") as td:
            base = Path(td)
            state = base / "hub-state"
            cache_a = base / "cache-a"
            cache_b = base / "cache-b"

            with _RunningHub(state, token=token) as hub:
                admin = HubClient(hub.base_url, token=token)

                # Task 1: Worker A produces a verified receipt artifact.
                admin.enqueue_task({
                    "task_id": "step-1-produce",
                    "kind": "noop_echo",
                    "arch": "x86_64",
                    "payload": {"message": "hello-from-worker-a"},
                })

                worker_a = Worker(
                    hub_url=hub.base_url,
                    cache_dir=cache_a,
                    worker_id="worker-a",
                    host="node-a",
                    arch="x86_64",
                    token=token,
                )
                res_a = worker_a.run_once()
                self.assertIsNotNone(res_a)
                self.assertEqual(res_a["status"], "done")
                self.assertEqual(len(res_a["output_artifacts"]), 1)
                art_a_sha = res_a["output_artifacts"][0]

                # Task 2: Worker B consumes Worker A's exact CAS artifact and posts a blackboard finding.
                admin.enqueue_task({
                    "task_id": "step-2-consume",
                    "kind": "noop_echo",
                    "arch": "aarch64",
                    "input_artifacts": [art_a_sha],
                    "payload": {
                        "message": "consumed-worker-a-artifact",
                        "blackboard_topic": "propagation-check",
                        "blackboard_track": "h1",
                        "blackboard_summary": f"verified upstream artifact {art_a_sha[:12]}",
                        "blackboard_tags": ["e2e", "verified"],
                    },
                })

                worker_b = Worker(
                    hub_url=hub.base_url,
                    cache_dir=cache_b,
                    worker_id="worker-b",
                    host="node-b",
                    arch="aarch64",
                    token=token,
                )
                res_b = worker_b.run_once()
                self.assertIsNotNone(res_b)
                self.assertEqual(res_b["status"], "done")
                art_b_sha = res_b["output_artifacts"][0]

                # Verify Worker B's receipt captured Worker A's verified artifact.
                receipt_b = json.loads(worker_b.cache.fetch_bytes(admin, art_b_sha).decode())
                self.assertEqual(receipt_b["inputs"][0]["sha256"], art_a_sha)
                self.assertIn("hello-from-worker-a", receipt_b["inputs"][0]["preview"])

                # Tamper with Worker B's local cache copy -> fetch_bytes detects and repairs from hub!
                cached_blob = worker_b.cache.blob_path(art_a_sha)
                self.assertTrue(cached_blob.is_file())
                cached_blob.write_bytes(b"corrupted-local-bytes")
                repaired = worker_b.cache.fetch_bytes(admin, art_a_sha)
                self.assertEqual(hashlib.sha256(repaired).hexdigest(), art_a_sha)

                # Verify hub status & blackboard reflect full propagation.
                status = admin.status()
                self.assertEqual(status["queue_counts"]["done"], 2)
                self.assertEqual(status["cas_counts_by_kind"]["receipt"], 2)
                self.assertEqual(len(status["workers"]), 2)
                bb = admin.get_blackboard(topic="propagation-check", tag="verified")
                self.assertEqual(len(bb["findings"]), 1)
                self.assertEqual(bb["findings"][0]["author"], "worker-b")
                self.assertEqual(bb["findings"][0]["artifact_sha"], art_b_sha)

    def test_binary_sync_disp_verify_wire_discover_and_slots(self) -> None:
        with tempfile.TemporaryDirectory(prefix="disp-rsi-runners-") as td:
            base = Path(td)
            state = base / "hub-state"
            cache = base / "worker-cache"

            # Create tiny stub executables for disp_verify & wire_discover uploaded to CAS as `binary`.
            stub_disp = (
                "#!/bin/sh\n"
                "last=''\n"
                "for a in \"$@\"; do last=\"$a\"; done\n"
                "printf 'PASS %s (1/1)\\n' \"$last\"\n"
                "printf 'verify_ns mod decl 0 1 2 3 0 0 0\\n' >&2\n"
            ).encode("utf-8")
            stub_wire = (
                "#!/bin/sh\n"
                "printf '{\"rules_discovered\":4,\"rules_certifiable\":4,\"solved\":3}\\n'\n"
            ).encode("utf-8")
            sample_disp = b"test t = t\n"

            with _RunningHub(state) as hub:
                client = HubClient(hub.base_url)
                disp_bin_sha = client.upload_artifact(stub_disp, kind="binary", producer="builder")["sha256"]
                wire_bin_sha = client.upload_artifact(stub_wire, kind="binary", producer="builder")["sha256"]
                src_sha = client.upload_artifact(sample_disp, kind="receipt", producer="builder")["sha256"]

                # Refuse syncing non-binary artifact as executable.
                local_cache = LocalCASCache(cache)
                with self.assertRaises(ValueError):
                    local_cache.sync_binary(client, src_sha)

                client.enqueue_task({
                    "task_id": "t-disp",
                    "kind": "disp_verify",
                    "priority": 20,
                    "payload": {
                        "binary_sha": disp_bin_sha,
                        "source_artifact_sha": src_sha,
                        "source_filename": "smoke.test.disp",
                        "mode": "test",
                        "cold": True,
                    },
                })
                client.enqueue_task({
                    "task_id": "t-wire",
                    "kind": "wire_discover",
                    "priority": 10,
                    "payload": {
                        "binary_sha": wire_bin_sha,
                        "threads": 2,
                        "max_k": 15,
                        "rule_size": 3,
                        "include_certs": True,
                        "blackboard_topic": "wire-rules",
                    },
                })
                # Reject unsafe payload override cleanly (marks task failed without running anything).
                client.enqueue_task({
                    "task_id": "t-unsafe",
                    "kind": "disp_verify",
                    "priority": 5,
                    "payload": {"command": "echo pwned", "target": "../etc/passwd"},
                })

                w = Worker(hub_url=hub.base_url, cache_dir=cache, worker_id="runner-1", host="node-r")
                r1 = w.run_once()
                self.assertEqual(r1["task_id"], "t-disp")
                self.assertEqual(r1["status"], "done")
                self.assertEqual(r1["result"]["checked_decls"], 1)
                self.assertEqual(r1["result"]["test_passes"], 1)

                r2 = w.run_once()
                self.assertEqual(r2["task_id"], "t-wire")
                self.assertEqual(r2["status"], "done")
                wire_arts = client.list_artifacts(kind="wire_rule")
                self.assertEqual(len(wire_arts), 1)
                self.assertEqual(wire_arts[0]["sha256"], r2["output_artifacts"][0])

                r3 = w.run_once()
                self.assertEqual(r3["task_id"], "t-unsafe")
                self.assertEqual(r3["status"], "failed")
                self.assertIn("rejects", r3["error"])

                # Multi-slot CLI supervisor (--slots 2 --once) drains 2 queued tasks cleanly.
                client.enqueue_task({"task_id": "t-slot-1", "kind": "noop_echo", "payload": {"message": "s1"}})
                client.enqueue_task({"task_id": "t-slot-2", "kind": "noop_echo", "payload": {"message": "s2"}})
                proc = subprocess.run(
                    [
                        sys.executable, "-B", str(ROOT / "scripts/rsi/worker.py"),
                        "--hub-url", hub.base_url,
                        "--cache-dir", str(base / "slot-cache"),
                        "--worker-id", "sup-test",
                        "--slots", "2",
                        "--once",
                    ],
                    capture_output=True,
                    text=True,
                    timeout=15,
                )
                self.assertEqual(proc.returncode, 0, f"stderr={proc.stderr}")
                st = client.status()
                self.assertEqual(st["queue_counts"]["pending"], 0)
                self.assertEqual(st["queue_counts"]["done"], 4)


if __name__ == "__main__":
    unittest.main()
