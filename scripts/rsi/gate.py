#!/usr/bin/env python
"""Sandboxed, serialized x86-64 Acceptance Gate for Continuous RSI.

Enforces:
- Single concurrent execution via permanent flock (`$RSI_STATE_DIR/locks/acceptance.lock`, never unlinked).
- Rebase onto latest `origin/main` in an isolated scratch worktree.
- Tier 1a hard block, Tier 1b human-merge-only flag + incumbent `main` cross-check with matching
  checked-declaration counts, and worker `lib/**/*.disp`-only restriction (`--from-worker`).
- Networkless (`unshare -Urn` when available), scrubbed-`$HOME`, fresh-`DISP_MOD_CACHE_DIR` execution.
- Full CI Stage 2 parity (`core/export.py --check` + `--ext`, `core/export_min.py --check`,
  both strict `disp lint` rulesets, `repo-hygiene.py`, `sync-examples.py --check`,
  `test-compiler-key.sh`, `web-compiler.py --ensure --no-download`).
- Stage progress heartbeats (`gate-status.json`) for per-stage watchdog deadline enforcement.
"""

from __future__ import annotations

import argparse
import json
import os
from pathlib import Path
import shutil
import signal
import subprocess
import sys
import tempfile
import time
from typing import Any

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

from rsi.checker_gate import (
    load_checker_policy,
    load_checker_proposal,
    maybe_run_witness_smoke,
    run_checker_benchmark,
    validate_checker_worktree_scope,
    verify_checker_proposal,
)
from rsi.common import (
    append_jsonl,
    classify_diff_paths,
    load_config,
    permanent_lock,
    scan_privacy,
    state_paths,
    utc_now,
    write_json_atomic,
)


def sandbox_prefix(use_sandbox: bool) -> list[str]:
    if not use_sandbox:
        return []
    r = subprocess.run(["unshare", "-Urn", "true"], capture_output=True)
    if r.returncode == 0:
        return ["unshare", "-Urn", "--"]
    return []


def scrubbed_env(worktree: Path, cache_dir: Path, fake_home: Path) -> dict[str, str]:
    safe_keys = ("PATH", "LANG", "LC_ALL", "TERM", "TZ", "TMPDIR", "LD_LIBRARY_PATH")
    env = {k: os.environ[k] for k in safe_keys if k in os.environ}
    env["HOME"] = str(fake_home)
    env["XDG_CONFIG_HOME"] = str(fake_home / ".config")
    env["XDG_CACHE_HOME"] = str(fake_home / ".cache")
    env["DISP_ROOT"] = str(worktree)
    env["DISP_MOD_CACHE_DIR"] = str(cache_dir)
    env["DISP_NO_CAP"] = "0"
    env["DISP_MEM_MAX"] = "5G"
    env["DISP_SWAP_MAX"] = "0"
    env["PYTHONUNBUFFERED"] = "1"
    return env


def run_step(
    cmd: list[str],
    *,
    cwd: Path,
    env: dict[str, str],
    timeout_s: int,
    prefix: list[str],
) -> tuple[int, str, str]:
    full = [*prefix, *cmd]
    proc = subprocess.Popen(
        full,
        cwd=cwd,
        env=env,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        start_new_session=True,
    )
    try:
        out, err = proc.communicate(timeout=timeout_s)
        return proc.returncode, out, err
    except subprocess.TimeoutExpired:
        try:
            os.killpg(proc.pid, signal.SIGTERM)
        except OSError:
            proc.terminate()
        try:
            out, _err = proc.communicate(timeout=2)
        except subprocess.TimeoutExpired:
            try:
                os.killpg(proc.pid, signal.SIGKILL)
            except OSError:
                proc.kill()
            out, _err = proc.communicate()
        return 124, str(out or ""), f"timeout after {timeout_s}s"


def count_checked_decls(stderr_text: str) -> int:
    return sum(1 for ln in stderr_text.splitlines() if ln.startswith("verify_ns "))


def collect_diff_paths(wt: Path, base_ref: str) -> tuple[list[str] | None, str, str]:
    """Collect changed paths without rename elision or path quoting; fail closed on git/UTF-8 error."""
    r = subprocess.run(
        ["git", "-c", "core.quotePath=false", "diff", "--no-renames", "--name-only", "-z", f"{base_ref}..HEAD"],
        cwd=wt,
        capture_output=True,
    )
    if r.returncode != 0:
        return None, f"git_diff_failed (rc={r.returncode})", r.stderr.decode("utf-8", errors="replace")
    changed: list[str] = []
    for raw_entry in r.stdout.split(b"\0"):
        if not raw_entry:
            continue
        try:
            changed.append(raw_entry.decode("utf-8"))
        except UnicodeDecodeError:
            return None, "non_utf8_diff_path", f"NON_UTF8_PATH: {raw_entry!r}"
    return changed, "", ""


def set_gate_status(paths: dict[str, Path], *, active: bool, run_id: str, stage: str) -> None:
    now = utc_now()
    write_json_atomic(
        paths["gate_status"],
        {
            "active": active,
            "run_id": run_id,
            "stage": stage,
            "stage_started_at": now if active else None,
            "updated_at": now,
            "pid": os.getpid() if active else None,
        },
        paths["locks"] / "gate_status.lock",
    )


def run_gate(
    cfg: dict[str, Any],
    *,
    run_id: str,
    branch: str,
    profile: str,
    from_worker: bool,
    verify_targets: list[str],
    dry_run_main: bool,
    use_sandbox: bool,
    base_ref: str,
    checker_proposal: Path | None = None,
) -> dict[str, Any]:
    paths = state_paths(cfg["state_dir"])
    runs_lock = paths["locks"] / "swarm_runs.lock"
    start_ts = utc_now()
    t0 = time.monotonic()

    def record_event(status: str, stage: str, **extra: Any) -> None:
        ev = {
            "run_id": run_id,
            "ts": utc_now(),
            "started_at": start_ts,
            "branch": branch,
            "profile": profile,
            "stage": stage,
            "status": status,
            "elapsed_s": round(time.monotonic() - t0, 2),
            **extra,
        }
        append_jsonl(paths["swarm_runs"], [ev], runs_lock)

    with permanent_lock(paths["locks"] / "acceptance.lock", blocking=True):
        set_gate_status(paths, active=True, run_id=run_id, stage="rebase")
        record_event("running", "rebase", worker="control", quota_bucket="gate")
        tmp_root = Path(tempfile.mkdtemp(prefix="disp-rsi-gate-"))
        wt = tmp_root / "wt"
        base_wt = tmp_root / "base_wt"
        fake_home = tmp_root / "home"
        cache_dir = tmp_root / "mod-cache"
        fake_home.mkdir()
        cache_dir.mkdir()
        log_file = paths["logs"] / f"{run_id}.log"
        log_chunks: list[str] = []

        def finish(status: str, stage: str, reason: str = "", **extra: Any) -> dict[str, Any]:
            log_file.write_text("\n".join(log_chunks), encoding="utf-8")
            set_gate_status(paths, active=False, run_id="", stage="idle")
            res = {
                "run_id": run_id,
                "status": status,
                "stage": stage,
                "reject_reason": reason,
                "ended_at": utc_now(),
                "log_relpath": log_file.name,
                **extra,
            }
            record_event(status, stage, reject_reason=reason, ended_at=res["ended_at"], log_relpath=log_file.name, **extra)
            if dry_run_main:
                prev = {}
                mh_path = paths["base"] / "main-health.json"
                if mh_path.is_file():
                    try:
                        prev = json.loads(mh_path.read_text(encoding="utf-8"))
                    except json.JSONDecodeError:
                        prev = {}
                fails = 0 if status == "promoted" else int(prev.get("consecutive_failures", 0)) + 1
                write_json_atomic(
                    mh_path,
                    {
                        "ts": utc_now(),
                        "ok": status == "promoted",
                        "consecutive_failures": fails,
                        "last_error": reason,
                        "run_id": run_id,
                    },
                    paths["locks"] / "main_health.lock",
                )
            return res

        try:
            proposal: dict[str, Any] | None = None
            checker_policy: dict[str, Any] | None = None
            if profile == "checker":
                if checker_proposal is None:
                    return finish("rejected", "scope", "missing_checker_proposal")
                try:
                    proposal = load_checker_proposal(checker_proposal)
                    checker_policy = load_checker_policy(cfg)
                except (OSError, json.JSONDecodeError, ValueError) as exc:
                    log_chunks.append(f"INVALID_CHECKER_PROPOSAL: {exc}")
                    return finish("rejected", "scope", f"invalid_checker_proposal: {exc}")

            base_res = subprocess.run(
                ["git", "rev-parse", "--verify", f"{base_ref}^{{commit}}"],
                cwd=ROOT,
                capture_output=True,
                text=True,
            )
            if base_res.returncode != 0:
                log_chunks.append(base_res.stderr)
                return finish("rejected", "rebase", f"invalid_base_ref: {base_ref}")
            base_sha = base_res.stdout.strip()

            ref = base_sha if dry_run_main else branch
            r = subprocess.run(["git", "worktree", "add", "--detach", str(wt), ref], cwd=ROOT, capture_output=True, text=True)
            if r.returncode != 0:
                log_chunks.append(r.stderr)
                return finish("rejected", "rebase", f"worktree_add_failed: {r.stderr.strip()[:120]}")

            if proposal is not None:
                rb = subprocess.run(["git", "worktree", "add", "--detach", str(base_wt), base_sha], cwd=ROOT, capture_output=True, text=True)
                if rb.returncode != 0:
                    log_chunks.append(rb.stderr)
                    return finish("rejected", "rebase", f"base_worktree_add_failed: {rb.stderr.strip()[:120]}")

            if not dry_run_main:
                rr = subprocess.run(["git", "rebase", base_sha], cwd=wt, capture_output=True, text=True)
                if rr.returncode != 0:
                    subprocess.run(["git", "rebase", "--abort"], cwd=wt, capture_output=True)
                    log_chunks.append(rr.stderr)
                    return finish("rejected", "rebase", "rebase_conflict")

            changed, diff_err, diff_detail = collect_diff_paths(wt, base_sha)
            if changed is None:
                log_chunks.append(diff_detail)
                status = "needs_human" if diff_err == "non_utf8_diff_path" else "rejected"
                return finish(status, "scope", diff_err)
            effective_from_worker = from_worker or (proposal is not None)
            tier = classify_diff_paths(changed, from_worker=effective_from_worker)
            if (tier["blocked"] or (proposal is not None and tier["human_merge_required"])) and not dry_run_main:
                reason = "tcb_tier1a_blocked" if tier["tier1a"] else ("checker_tier1b_blocked" if tier["human_merge_required"] else "worker_scope_violation")
                log_chunks.append(json.dumps(tier, indent=2))
                return finish("needs_human", "scope", reason, tier=tier)

            scope_info: dict[str, Any] = {}
            if proposal is not None:
                scope_info = validate_checker_worktree_scope(
                    proposal,
                    changed=changed,
                    wt=wt,
                    base_wt=base_wt,
                    dry_run_main=dry_run_main,
                )
                if not scope_info["ok"]:
                    log_chunks.append(f"CHECKER_SCOPE_REJECTED: {scope_info['reason']}")
                    return finish("needs_human", "scope", scope_info["reason"], tier=tier)

            diff_txt_r = subprocess.run(
                ["git", "-c", "core.quotePath=false", "diff", "--no-renames", f"{base_sha}..HEAD"],
                cwd=wt,
                capture_output=True,
                text=True,
                errors="replace",
            )
            if diff_txt_r.returncode != 0:
                log_chunks.append(diff_txt_r.stderr)
                return finish("rejected", "scope", f"git_diff_text_failed (rc={diff_txt_r.returncode})")
            diff_txt = diff_txt_r.stdout
            priv_hits = scan_privacy(diff_txt, extra_forbidden=cfg.get("privacy_forbidden", []))
            if priv_hits:
                log_chunks.append(f"PRIVACY_HITS: {priv_hits}")
                return finish("rejected", "scope", f"privacy_violation ({len(priv_hits)} hits)")

            set_gate_status(paths, active=True, run_id=run_id, stage="verify")
            prefix = sandbox_prefix(use_sandbox)
            env = scrubbed_env(wt, cache_dir, fake_home)
            incumbent = Path(cfg.get("incumbent_disp") or (ROOT / ".disp-cache/native/disp")).resolve()
            if not incumbent.is_file():
                return finish("aborted", "verify", f"missing_incumbent_disp: {incumbent}")

            # Stage 2: repo hygiene, exports, examples, compiler key, strict lint, web snapshot check.
            stage2_cmds = [
                ("repo_hygiene", [sys.executable, "scripts/repo-hygiene.py"], 120),
                ("sync_examples", [sys.executable, "scripts/sync-examples.py", "--check"], 120),
                ("compiler_key", ["./scripts/test-compiler-key.sh"], 120),
                ("export_core", [sys.executable, "core/export.py", "--compiler", str(incumbent), "--check"], 180),
                ("export_min", [sys.executable, "core/export_min.py", "--compiler", str(incumbent), "--check"], 180),
                ("export_ext", [sys.executable, "core/export.py", "--compiler", str(incumbent), "--check", "--ext"], 180),
                ("web_snap", [sys.executable, "scripts/web-compiler.py", "--ensure", "--no-download", "--compiler", str(incumbent)], 120),
                ("lint_docs", [str(incumbent), "lint", "--strict", "--docs", "core", "lib"], 240),
                ("lint_style", [str(incumbent), "lint", "--strict", "--rules=no-nested-pair-ctor,prefer-tuple,no-pair-chain,prefer-try", "core", "lib"], 240),
            ]
            for label, cmd, timeout_s in stage2_cmds:
                rc, out, err = run_step(cmd, cwd=wt, env=env, timeout_s=timeout_s, prefix=prefix)
                log_chunks.append(f"=== {label} (rc={rc}) ===\n{out[-2000:]}\n{err[-2000:]}")
                if rc != 0:
                    return finish("rejected", "verify", f"{label}_failed (rc={rc})")

            # Cross-verify explicit targets cold (DISP_MOD_CACHE=0) and warm, asserting matching checked-decl counts.
            cold_s_total = 0.0
            warm_s_total = 0.0
            for tgt in verify_targets:
                cold_env = dict(env, DISP_MOD_CACHE="0")
                tc0 = time.monotonic()
                rc_c, out_c, err_c = run_step([str(incumbent), "test", "--verify", "--profile", tgt], cwd=wt, env=cold_env, timeout_s=600, prefix=prefix)
                cold_s_total += time.monotonic() - tc0
                log_chunks.append(f"=== verify_cold:{tgt} (rc={rc_c}) ===\n{out_c[-1500:]}\n{err_c[-1500:]}")
                if rc_c != 0:
                    return finish("rejected", "verify", f"cold_verify_failed:{tgt}")
                cold_decls = count_checked_decls(err_c)

                warm_env = dict(env, DISP_MOD_CACHE="1")
                tw0 = time.monotonic()
                rc_w, out_w, err_w = run_step([str(incumbent), "test", "--verify", "--profile", tgt], cwd=wt, env=warm_env, timeout_s=600, prefix=prefix)
                warm_s_total += time.monotonic() - tw0
                log_chunks.append(f"=== verify_warm:{tgt} (rc={rc_w}) ===\n{out_w[-1500:]}\n{err_w[-1500:]}")
                if rc_w != 0:
                    return finish("rejected", "verify", f"warm_verify_failed:{tgt}")
                warm_decls = count_checked_decls(err_w)
                if cold_decls != warm_decls:
                    return finish("rejected", "verify", f"decl_count_mismatch:{tgt} ({cold_decls}!={warm_decls})")

            checker_extra: dict[str, Any] = {}
            if proposal is not None and checker_policy is not None:
                cand_sha_r = subprocess.run(["git", "rev-parse", "HEAD"], cwd=wt, capture_output=True, text=True)
                effective_preset = checker_policy.get("benchmark_preset") or proposal["benchmark_preset"]
                admission_record: dict[str, Any] = {
                    "proposal_id": proposal["proposal_id"],
                    "module": proposal["module"],
                    "module_sha256": scope_info.get("module_sha256", ""),
                    "test_module": proposal["test_module"],
                    "test_module_sha256": scope_info.get("test_module_sha256", ""),
                    "candidate_checker": proposal["candidate_checker"],
                    "binding_mode": proposal["binding_mode"],
                    "translator": proposal["translator"] or "id_comb",
                    "same_claim": "same_claim_check" if proposal["translator"] is not None else "tree_eq",
                    "refinement_theorem": proposal["refinement_theorem"],
                    "target": proposal["target"],
                    "benchmark_preset": effective_preset,
                    "baseline_ref": base_ref,
                    "baseline_sha": base_sha,
                    "candidate_sha": cand_sha_r.stdout.strip() if cand_sha_r.returncode == 0 else "",
                    "policy": checker_policy,
                    "bound_refinement_verified": False,
                }
                checker_extra["checker_proposal_id"] = proposal["proposal_id"]
                checker_extra["admission_record"] = admission_record

                set_gate_status(paths, active=True, run_id=run_id, stage="checker_verify")
                checker_cache_dir = tmp_root / "checker-mod-cache"
                vres = verify_checker_proposal(
                    proposal,
                    wt=wt,
                    incumbent=incumbent,
                    env=env,
                    prefix=prefix,
                    run_step_fn=run_step,
                    cache_dir=checker_cache_dir,
                    bind_dir=tmp_root / "checker-bind",
                )
                log_chunks.extend(vres.pop("logs", []))
                cold_s_total += float(vres.get("cold_verify_s", 0.0))
                warm_s_total += float(vres.get("warm_verify_s", 0.0))
                checker_extra["checker_verify"] = vres
                admission_record["bound_refinement_verified"] = bool(vres.get("bound_refinement_verified"))
                if not vres.get("ok"):
                    return finish(
                        "rejected",
                        "checker_verify",
                        str(vres.get("reason") or "checker_verify_failed"),
                        cold_verify_s=round(cold_s_total, 3),
                        warm_verify_s=round(warm_s_total, 3),
                        tier=tier,
                        sandboxed=bool(prefix),
                        **checker_extra,
                    )

                set_gate_status(paths, active=True, run_id=run_id, stage="checker_bench")
                bres = run_checker_benchmark(
                    proposal,
                    wt=wt,
                    base_wt=base_wt,
                    incumbent=incumbent,
                    env=dict(env, DISP_MOD_CACHE_DIR=str(checker_cache_dir)),
                    prefix=prefix,
                    run_step_fn=run_step,
                    policy=checker_policy,
                    verify_cost_s=float(vres.get("cold_verify_s", 0.0)),
                )
                log_chunks.extend(bres.pop("logs", []))
                checker_extra["checker_bench"] = bres
                if "heldout" in bres:
                    checker_extra["paired_delta_pct"] = bres["heldout"]["median_delta_pct"]
                if "shift" in bres:
                    checker_extra["shift_delta_pct"] = bres["shift"]["median_delta_pct"]
                if "payback_runs" in bres:
                    checker_extra["payback_runs"] = bres["payback_runs"]
                if not bres.get("ok"):
                    return finish(
                        "rejected",
                        "checker_bench",
                        str(bres.get("reason") or "checker_bench_failed"),
                        cold_verify_s=round(cold_s_total, 3),
                        warm_verify_s=round(warm_s_total, 3),
                        tier=tier,
                        sandboxed=bool(prefix),
                        **checker_extra,
                    )

                set_gate_status(paths, active=True, run_id=run_id, stage="witness_export_smoke")
                wres = maybe_run_witness_smoke(
                    proposal,
                    wt=wt,
                    base_wt=base_wt,
                    incumbent=incumbent,
                    env=env,
                    prefix=prefix,
                    run_step_fn=run_step,
                    policy=checker_policy,
                )
                log_chunks.extend(wres.pop("logs", []))
                checker_extra["witness_export_smoke"] = wres
                if not wres.get("ok"):
                    return finish(
                        "rejected",
                        "witness_export_smoke",
                        str(wres.get("reason") or "witness_export_smoke_failed"),
                        cold_verify_s=round(cold_s_total, 3),
                        warm_verify_s=round(warm_s_total, 3),
                        tier=tier,
                        sandboxed=bool(prefix),
                        **checker_extra,
                    )

            # Experimental checker profile stays human-merge-only (`needs_human`) until candidate-bound
            # witness compaction and private held-out suites are wired.
            status = "promoted" if dry_run_main else ("needs_human" if (tier["human_merge_required"] or proposal is not None) else "pr_opened")
            return finish(
                status,
                "complete",
                "",
                cold_verify_s=round(cold_s_total, 3),
                warm_verify_s=round(warm_s_total, 3),
                tier=tier,
                sandboxed=bool(prefix),
                **checker_extra,
            )
        finally:
            if base_wt.exists():
                subprocess.run(["git", "worktree", "remove", "--force", str(base_wt)], cwd=ROOT, capture_output=True)
            subprocess.run(["git", "worktree", "remove", "--force", str(wt)], cwd=ROOT, capture_output=True)
            shutil.rmtree(tmp_root, ignore_errors=True)
            set_gate_status(paths, active=False, run_id="", stage="idle")


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--config", type=Path, help="External RSI config JSON (or RSI_CONFIG_FILE)")
    ap.add_argument("--run-id", default="", help="Unique run identifier")
    ap.add_argument("--branch", default="HEAD", help="Candidate branch/commit to evaluate")
    ap.add_argument("--base-ref", default="origin/main", help="Base ref to rebase against")
    ap.add_argument("--profile", choices=("runtime", "proof_cost", "library", "checker"), default="runtime")
    ap.add_argument("--checker-proposal", type=Path, help="Phase E Layer 2 checker proposal manifest JSON (required for --profile checker)")
    ap.add_argument("--from-worker", action="store_true", help="Enforce strict lib/**/*.disp-only worker diff scope")
    ap.add_argument("--verify", action="append", default=[], help="Disp test file to verify cold+warm (repeatable)")
    ap.add_argument("--dry-run-main", action="store_true", help="Health-check base_ref directly and update main-health.json")
    ap.add_argument("--no-sandbox", action="store_true", help="Disable unshare network namespace (for debugging only)")
    args = ap.parse_args()

    cfg = load_config(args.config)
    run_id = args.run_id or f"gate-{int(time.time())}"
    res = run_gate(
        cfg,
        run_id=run_id,
        branch=args.branch,
        profile=args.profile,
        from_worker=args.from_worker,
        verify_targets=args.verify,
        dry_run_main=args.dry_run_main,
        use_sandbox=not args.no_sandbox,
        base_ref=args.base_ref,
        checker_proposal=args.checker_proposal,
    )
    print(json.dumps(res, indent=2))
    return 0 if res["status"] in ("promoted", "pr_opened", "needs_human") else 1


if __name__ == "__main__":
    raise SystemExit(main())
