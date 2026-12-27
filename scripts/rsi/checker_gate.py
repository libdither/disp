#!/usr/bin/env python
"""Phase E: Automated RSI Layer 2 Checker-Proposal Gate.

Verifies untrusted Layer 2 checker optimization proposals against frozen Layer 0/1
(`core/min_kernel.disp` or `core/kernel.disp`) without ever modifying Tier 1a TCB files:

1. Strict proposal manifest validation (no arbitrary shell commands, no Tier 1a paths,
   enforced `max_shift_regression_pct <= 0.0`).
2. Cold (`DISP_MOD_CACHE=0`) + warm (`DISP_MOD_CACHE=1`) kernel verification under the
   incumbent `disp` binary with matching checked-declaration counts AND explicit proof
   that the claimed `refinement_theorem` appeared in `verify_ns` profiling output (blocking
   `raw`/root-file verification bypasses).
3. Paired alternating AB/BA performance scoring on held-out workloads (requiring median
   gain >= `min_gain_pct` and win ratio >= `min_win_ratio`) plus strict `<= 0%` regression
   gating on unseen-domain shift workloads, with amortized verification-cost payback.
4. Periodic chain compaction via verified `core/export_witness.py --target <min|kernel>`
   running strictly inside the isolated scratch worktree (never mutating the live repo).
"""

from __future__ import annotations

import hashlib
import json
import math
from pathlib import Path
import posixpath
import re
import statistics
import sys
import time
from typing import Any, Callable

ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "scripts"))

from rsi.common import classify_diff_paths

PROPOSAL_ID_RE = re.compile(r"^[A-Za-z0-9._-]{1,80}$")
DISP_IDENT_RE = re.compile(r"^[A-Za-z_][A-Za-z0-9_]*$")
WITNESS_EXPORT_RE = re.compile(
    r"^(?P<target>min|kernel)_witness exported: "
    r"hop1=(?P<hop1>[0-9a-f]+)\.\.\. "
    r"hop2=(?P<hop2>[0-9a-f]+)\.\.\. "
    r"\((?P<unique>\d+) unique nodes, (?P<shared>\d+) shared bindings, (?P<steps>\d+) trace steps\)$"
)

ALLOWED_TARGETS = frozenset({"min", "kernel"})
ALLOWED_BENCHMARK_PRESETS = frozenset({
    "layer2_trie_small",
    "layer2_trie_scale",
    "layer2_trie_all",
})


def _validate_lib_disp_path(raw: Any, field: str) -> str:
    if not isinstance(raw, str) or not raw.strip():
        raise ValueError(f"{field} must be a non-empty repo-relative .disp path")
    if any(ord(ch) < 32 or ord(ch) == 127 for ch in raw):
        raise ValueError(f"{field} contains control characters")
    s = raw.strip()
    if s.startswith(("/", "\\")) or '"' in s or "'" in s:
        raise ValueError(f"{field} must be a clean repo-relative path: {raw!r}")
    norm = posixpath.normpath(s.replace("\\", "/"))
    while norm.startswith("./"):
        norm = norm[2:]
    if norm == ".." or norm.startswith("../"):
        raise ValueError(f"{field} escapes repository root: {raw!r}")
    if not (norm.startswith("lib/") and norm.endswith(".disp")):
        raise ValueError(f"{field} must reside under lib/**/*.disp: {norm!r}")
    cls = classify_diff_paths([norm], from_worker=True)
    if cls["blocked"] or cls["human_merge_required"]:
        raise ValueError(f"{field} rejected by trust-tier policy (must be Tier 2/3 lib/**/*.disp): {norm!r}")
    return norm


def validate_checker_proposal(raw: Any) -> dict[str, Any]:
    """Validate and normalize a Phase E Layer 2 checker-proposal manifest."""
    if not isinstance(raw, dict):
        raise ValueError("checker proposal manifest must be a JSON object")
    if raw.get("schema") != 1:
        raise ValueError(f"unsupported checker proposal schema: {raw.get('schema')!r} (expected 1)")

    proposal_id = raw.get("proposal_id")
    if not isinstance(proposal_id, str) or not PROPOSAL_ID_RE.match(proposal_id):
        raise ValueError(f"invalid proposal_id: {proposal_id!r}")

    module = _validate_lib_disp_path(raw.get("module"), "module")
    test_module = _validate_lib_disp_path(raw.get("test_module"), "test_module")
    if module == test_module:
        raise ValueError("test_module must be a separate driver importing module (annotations in root files are not verified)")

    refinement_theorem = raw.get("refinement_theorem")
    if not isinstance(refinement_theorem, str) or not DISP_IDENT_RE.match(refinement_theorem):
        raise ValueError(f"invalid refinement_theorem identifier: {refinement_theorem!r}")

    target = raw.get("target", "min")
    if not isinstance(target, str) or target not in ALLOWED_TARGETS:
        raise ValueError(f"invalid target {target!r}; expected one of {sorted(ALLOWED_TARGETS)}")

    benchmark_preset = raw.get("benchmark_preset", "layer2_trie_scale")
    if not isinstance(benchmark_preset, str) or benchmark_preset not in ALLOWED_BENCHMARK_PRESETS:
        raise ValueError(
            f"invalid benchmark_preset {benchmark_preset!r}; expected one of {sorted(ALLOWED_BENCHMARK_PRESETS)}"
        )

    # Disallow arbitrary command fields so untrusted proposals can never inject shell/argv execution.
    for forbidden in ("cmd", "command", "heldout_cmd", "shift_cmd", "bench_cmd", "shell"):
        if forbidden in raw:
            raise ValueError(f"arbitrary command field {forbidden!r} is forbidden in checker proposals")

    pairs = raw.get("pairs", 5)
    if isinstance(pairs, bool) or not isinstance(pairs, int) or not (1 <= pairs <= 50):
        raise ValueError(f"pairs must be an integer in 1..50, got {pairs!r}")

    min_gain_pct = raw.get("min_gain_pct", 5.0)
    if isinstance(min_gain_pct, bool) or not isinstance(min_gain_pct, (int, float)) or not math.isfinite(min_gain_pct) or min_gain_pct < 0.0:
        raise ValueError(f"min_gain_pct must be a finite number >= 0.0, got {min_gain_pct!r}")

    min_win_ratio = raw.get("min_win_ratio", 0.8)
    if isinstance(min_win_ratio, bool) or not isinstance(min_win_ratio, (int, float)) or not math.isfinite(min_win_ratio) or not (0.5 < min_win_ratio <= 1.0):
        raise ValueError(f"min_win_ratio must be in (0.5, 1.0], got {min_win_ratio!r}")

    max_shift_regression_pct = raw.get("max_shift_regression_pct", 0.0)
    if (
        isinstance(max_shift_regression_pct, bool)
        or not isinstance(max_shift_regression_pct, (int, float))
        or not math.isfinite(max_shift_regression_pct)
        or max_shift_regression_pct > 0.0
    ):
        raise ValueError(
            f"max_shift_regression_pct must be <= 0.0 (strict unseen-domain shift gate), got {max_shift_regression_pct!r}"
        )

    compact_witness = raw.get("compact_witness", False)
    if not isinstance(compact_witness, bool):
        raise ValueError(f"compact_witness must be a boolean, got {compact_witness!r}")

    chain_hops = raw.get("chain_hops", 1)
    if isinstance(chain_hops, bool) or not isinstance(chain_hops, int) or chain_hops < 1:
        raise ValueError(f"chain_hops must be an integer >= 1, got {chain_hops!r}")

    max_chain_hops = raw.get("max_chain_hops", 4)
    if isinstance(max_chain_hops, bool) or not isinstance(max_chain_hops, int) or max_chain_hops < 1:
        raise ValueError(f"max_chain_hops must be an integer >= 1, got {max_chain_hops!r}")

    return {
        "schema": 1,
        "proposal_id": proposal_id,
        "module": module,
        "test_module": test_module,
        "refinement_theorem": refinement_theorem,
        "target": target,
        "benchmark_preset": benchmark_preset,
        "pairs": pairs,
        "min_gain_pct": float(min_gain_pct),
        "min_win_ratio": float(min_win_ratio),
        "max_shift_regression_pct": float(max_shift_regression_pct),
        "compact_witness": compact_witness,
        "chain_hops": chain_hops,
        "max_chain_hops": max_chain_hops,
    }


def load_checker_proposal(path: Path) -> dict[str, Any]:
    raw = json.loads(path.read_text(encoding="utf-8"))
    return validate_checker_proposal(raw)


def parse_verify_ns_decls(stderr_text: str) -> list[tuple[str, str]]:
    """Extract `(module_path, decl_name)` pairs from `disp test --verify --profile` stderr."""
    out: list[tuple[str, str]] = []
    for ln in stderr_text.splitlines():
        if not ln.startswith("verify_ns "):
            continue
        parts = ln.split()
        if len(parts) >= 3:
            out.append((parts[1], parts[2]))
    return out


def _module_path_matches(observed_path: str, expected_rel: str) -> bool:
    obs = posixpath.normpath(observed_path.replace("\\", "/"))
    while obs.startswith("./"):
        obs = obs[2:]
    exp = posixpath.normpath(expected_rel.replace("\\", "/"))
    while exp.startswith("./"):
        exp = exp[2:]
    return obs == exp or obs.endswith("/" + exp)


def theorem_was_verified(stderr_text: str, module_rel: str, theorem_name: str) -> bool:
    """Return True iff `theorem_name` was explicitly kernel-verified in `module_rel`."""
    for mod_path, decl_name in parse_verify_ns_decls(stderr_text):
        if decl_name == theorem_name and _module_path_matches(mod_path, module_rel):
            return True
    return False


def verify_checker_proposal(
    proposal: dict[str, Any],
    *,
    wt: Path,
    incumbent: Path,
    env: dict[str, str],
    prefix: list[str],
    run_step_fn: Callable[..., tuple[int, str, str]],
    cache_dir: Path,
    timeout_s: int = 900,
) -> dict[str, Any]:
    """Run cold + warm verification under incumbent `disp`, enforcing theorem presence and decl parity."""
    test_mod = proposal["test_module"]
    mod = proposal["module"]
    thm = proposal["refinement_theorem"]

    if not (wt / mod).is_file():
        return {"ok": False, "reason": f"missing_module:{mod}", "logs": []}
    if not (wt / test_mod).is_file():
        return {"ok": False, "reason": f"missing_test_module:{test_mod}", "logs": []}

    cache_dir.mkdir(parents=True, exist_ok=True)
    logs: list[str] = []

    cold_env = dict(env, DISP_MOD_CACHE="0", DISP_MOD_CACHE_DIR=str(cache_dir))
    tc0 = time.monotonic()
    rc_c, out_c, err_c = run_step_fn(
        [str(incumbent), "test", "--verify", "--profile", test_mod],
        cwd=wt,
        env=cold_env,
        timeout_s=timeout_s,
        prefix=prefix,
    )
    cold_s = time.monotonic() - tc0
    logs.append(f"=== checker_verify_cold:{test_mod} (rc={rc_c}) ===\n{out_c[-1500:]}\n{err_c[-1500:]}")
    if rc_c != 0:
        return {"ok": False, "reason": f"checker_cold_verify_failed:{test_mod}", "cold_verify_s": round(cold_s, 3), "logs": logs}

    cold_decls = parse_verify_ns_decls(err_c)
    if not theorem_was_verified(err_c, mod, thm):
        return {
            "ok": False,
            "reason": f"refinement_theorem_not_verified:{mod}:{thm}",
            "cold_verify_s": round(cold_s, 3),
            "cold_decls": len(cold_decls),
            "logs": logs,
        }

    warm_env = dict(env, DISP_MOD_CACHE="1", DISP_MOD_CACHE_DIR=str(cache_dir))
    tw0 = time.monotonic()
    rc_w, out_w, err_w = run_step_fn(
        [str(incumbent), "test", "--verify", "--profile", test_mod],
        cwd=wt,
        env=warm_env,
        timeout_s=timeout_s,
        prefix=prefix,
    )
    warm_s = time.monotonic() - tw0
    logs.append(f"=== checker_verify_warm:{test_mod} (rc={rc_w}) ===\n{out_w[-1500:]}\n{err_w[-1500:]}")
    if rc_w != 0:
        return {
            "ok": False,
            "reason": f"checker_warm_verify_failed:{test_mod}",
            "cold_verify_s": round(cold_s, 3),
            "warm_verify_s": round(warm_s, 3),
            "logs": logs,
        }

    warm_decls = parse_verify_ns_decls(err_w)
    if len(cold_decls) != len(warm_decls):
        return {
            "ok": False,
            "reason": f"checker_decl_count_mismatch:{test_mod} ({len(cold_decls)}!={len(warm_decls)})",
            "cold_verify_s": round(cold_s, 3),
            "warm_verify_s": round(warm_s, 3),
            "cold_decls": len(cold_decls),
            "warm_decls": len(warm_decls),
            "logs": logs,
        }
    if not theorem_was_verified(err_w, mod, thm):
        return {
            "ok": False,
            "reason": f"refinement_theorem_missing_warm:{mod}:{thm}",
            "cold_verify_s": round(cold_s, 3),
            "warm_verify_s": round(warm_s, 3),
            "logs": logs,
        }

    return {
        "ok": True,
        "reason": "",
        "cold_verify_s": round(cold_s, 3),
        "warm_verify_s": round(warm_s, 3),
        "checked_decls": len(cold_decls),
        "verified_theorem": f"{mod}:{thm}",
        "logs": logs,
    }


def _validate_pairs(pairs: list[dict[str, Any]], label: str) -> tuple[list[float], list[float], list[float], int]:
    if not isinstance(pairs, list) or not pairs:
        raise ValueError(f"{label} requires at least one AB/BA pair")
    orders: set[str] = set()
    deltas: list[float] = []
    gains: list[float] = []
    saved_ms: list[float] = []
    wins = 0
    for idx, p in enumerate(pairs):
        if not isinstance(p, dict):
            raise ValueError(f"{label}[{idx}] must be an object")
        order = p.get("order")
        if order not in ("AB", "BA"):
            raise ValueError(f"{label}[{idx}].order must be 'AB' or 'BA', got {order!r}")
        orders.add(order)
        base = p.get("baseline_ms")
        cand = p.get("candidate_ms")
        for k, v in (("baseline_ms", base), ("candidate_ms", cand)):
            if isinstance(v, bool) or not isinstance(v, (int, float)) or not math.isfinite(v) or v <= 0.0:
                raise ValueError(f"{label}[{idx}].{k} must be a finite number > 0, got {v!r}")
        delta_pct = (cand - base) / base * 100.0
        deltas.append(delta_pct)
        gains.append(-delta_pct)
        saved_ms.append(base - cand)
        if cand < base:
            wins += 1
    if len(pairs) >= 2 and orders != {"AB", "BA"}:
        raise ValueError(f"{label} must alternate AB and BA orders across >= 2 pairs (saw {sorted(orders)})")
    return deltas, gains, saved_ms, wins


def score_checker_benchmarks(
    *,
    heldout_pairs: list[dict[str, Any]],
    shift_pairs: list[dict[str, Any]],
    min_gain_pct: float = 5.0,
    min_win_ratio: float = 0.8,
    max_shift_regression_pct: float = 0.0,
    verify_cost_s: float = 0.0,
) -> dict[str, Any]:
    """Score paired AB/BA held-out gains and enforce the strict <= 0% unseen-domain shift gate."""
    if max_shift_regression_pct > 0.0:
        raise ValueError(f"max_shift_regression_pct must be <= 0.0, got {max_shift_regression_pct!r}")

    h_deltas, h_gains, h_saved_ms, h_wins = _validate_pairs(heldout_pairs, "heldout_pairs")
    s_deltas, _s_gains, _s_saved_ms, s_wins = _validate_pairs(shift_pairs, "shift_pairs")

    n_heldout = len(heldout_pairs)
    n_shift = len(shift_pairs)
    median_delta_pct = float(statistics.median(h_deltas))
    median_gain_pct = float(statistics.median(h_gains))
    win_ratio = h_wins / n_heldout
    required_wins = math.ceil(min_win_ratio * n_heldout - 1e-12)
    median_shift_delta_pct = float(statistics.median(s_deltas))
    median_saved_s = float(statistics.median(h_saved_ms)) / 1000.0
    payback_runs = round(verify_cost_s / median_saved_s, 2) if (verify_cost_s > 0.0 and median_saved_s > 0.0) else None

    heldout_ok = (median_gain_pct >= min_gain_pct - 1e-12) and (h_wins >= required_wins)
    shift_ok = median_shift_delta_pct <= max_shift_regression_pct + 1e-12

    reason = ""
    if not heldout_ok:
        if median_gain_pct < min_gain_pct - 1e-12:
            reason = f"heldout_gain_below_threshold ({median_gain_pct:.2f}% < {min_gain_pct:.2f}%)"
        else:
            reason = f"heldout_wins_below_threshold ({h_wins}/{n_heldout} < {required_wins}/{n_heldout})"
    elif not shift_ok:
        reason = f"unseen_shift_regression ({median_shift_delta_pct:+.2f}% > {max_shift_regression_pct:+.2f}%)"

    return {
        "ok": heldout_ok and shift_ok,
        "reason": reason,
        "heldout": {
            "pairs": n_heldout,
            "wins": h_wins,
            "required_wins": required_wins,
            "win_ratio": round(win_ratio, 4),
            "median_delta_pct": round(median_delta_pct, 3),
            "median_gain_pct": round(median_gain_pct, 3),
            "ok": heldout_ok,
        },
        "shift": {
            "pairs": n_shift,
            "wins": s_wins,
            "median_delta_pct": round(median_shift_delta_pct, 3),
            "max_regression_pct": round(max_shift_regression_pct, 3),
            "ok": shift_ok,
        },
        "payback_runs": payback_runs,
    }


def run_checker_benchmark(
    proposal: dict[str, Any],
    *,
    wt: Path,
    incumbent: Path,
    env: dict[str, str],
    prefix: list[str],
    run_step_fn: Callable[..., tuple[int, str, str]],
    verify_cost_s: float = 0.0,
    timeout_s: int = 600,
) -> dict[str, Any]:
    """Execute the trusted `bench-layer2-checker.py` harness and score held-out + shift gates."""
    bench_script = (ROOT / "scripts/bench-layer2-checker.py").resolve()
    if not bench_script.is_file():
        return {"ok": False, "reason": f"missing_benchmark_harness:{bench_script}", "logs": []}

    cmd = [
        sys.executable,
        str(bench_script),
        "--compiler",
        str(incumbent),
        "--root",
        str(wt),
        "--preset",
        proposal["benchmark_preset"],
        "--pairs",
        str(proposal["pairs"]),
        "--json",
    ]
    rc, out, err = run_step_fn(cmd, cwd=wt, env=env, timeout_s=timeout_s, prefix=prefix)
    logs = [f"=== checker_bench:{proposal['benchmark_preset']} (rc={rc}) ===\n{out[-2000:]}\n{err[-2000:]}"]
    if rc != 0:
        return {"ok": False, "reason": f"checker_bench_failed (rc={rc})", "logs": logs}

    try:
        payload = json.loads(out)
        scored = score_checker_benchmarks(
            heldout_pairs=payload["heldout_pairs"],
            shift_pairs=payload["shift_pairs"],
            min_gain_pct=proposal["min_gain_pct"],
            min_win_ratio=proposal["min_win_ratio"],
            max_shift_regression_pct=proposal["max_shift_regression_pct"],
            verify_cost_s=verify_cost_s,
        )
    except (json.JSONDecodeError, KeyError, ValueError) as exc:
        return {"ok": False, "reason": f"checker_bench_invalid_output:{exc}", "logs": logs}

    scored["logs"] = logs
    scored["preset"] = proposal["benchmark_preset"]
    return scored


def parse_witness_export_output(stdout_text: str) -> dict[str, Any] | None:
    """Parse summary telemetry emitted by `core/export_witness.py`."""
    for ln in reversed(stdout_text.splitlines()):
        m = WITNESS_EXPORT_RE.match(ln.strip())
        if m:
            return {
                "target": m.group("target"),
                "hop1_prefix": m.group("hop1"),
                "hop2_prefix": m.group("hop2"),
                "unique_nodes": int(m.group("unique")),
                "shared_bindings": int(m.group("shared")),
                "trace_steps": int(m.group("steps")),
            }
    return None


def _sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as f:
        for chunk in iter(lambda: f.read(65536), b""):
            h.update(chunk)
    return h.hexdigest()


def maybe_compact_witness(
    proposal: dict[str, Any],
    *,
    wt: Path,
    incumbent: Path,
    env: dict[str, str],
    prefix: list[str],
    run_step_fn: Callable[..., tuple[int, str, str]],
    no_lift: bool = False,
    timeout_s: int = 300,
) -> dict[str, Any]:
    """Run periodic chain compaction via `core/export_witness.py` inside the isolated worktree."""
    should_run = bool(proposal["compact_witness"]) or (proposal["chain_hops"] >= proposal["max_chain_hops"])
    if not should_run:
        return {"ran": False, "ok": True, "reason": "", "logs": []}

    wt_exporter = wt / "core/export_witness.py"
    trusted_exporter = ROOT / "core/export_witness.py"
    if not wt_exporter.is_file() or not trusted_exporter.is_file():
        return {"ran": True, "ok": False, "reason": "missing_export_witness_py", "logs": []}

    # Fail closed if the worktree exporter does not bit-match the trusted repository exporter.
    if _sha256_file(wt_exporter) != _sha256_file(trusted_exporter):
        return {"ran": True, "ok": False, "reason": "export_witness_tampered", "logs": []}

    cmd = [sys.executable, str(wt_exporter), "--target", proposal["target"], "--compiler", str(incumbent)]
    if no_lift:
        cmd.append("--no-lift")
    rc, out, err = run_step_fn(cmd, cwd=wt, env=env, timeout_s=timeout_s, prefix=prefix)
    logs = [f"=== witness_compact:{proposal['target']} (rc={rc}) ===\n{out[-1500:]}\n{err[-1500:]}"]
    if rc != 0:
        return {"ran": True, "ok": False, "reason": f"witness_compact_failed (rc={rc})", "logs": logs}

    parsed = parse_witness_export_output(out)
    if parsed is None:
        return {"ran": True, "ok": False, "reason": "witness_compact_unparseable_output", "logs": logs}
    return {"ran": True, "ok": True, "reason": "", "summary": parsed, "logs": logs}
