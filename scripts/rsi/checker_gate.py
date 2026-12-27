#!/usr/bin/env python
"""Phase E (experimental): Type-Bound Layer 2 Checker-Proposal Gate.

Verifies untrusted Layer 2 checker optimization proposals against frozen Layer 0/1
(`core/min_kernel.disp` or `core/kernel.disp`) without ever modifying Tier 1a TCB files:

1. Strict proposal manifest validation: descriptive identifiers only (`lib/theories/**/*.disp`,
   no whitespace/symlinks/control chars, no Tier 1a/1b paths, no arbitrary shell fields, and no
   policy-threshold overrides — all admission thresholds come strictly from trusted gate config).
2. Complete worktree diff scope enforcement independent of `--from-worker` (every changed path
   must be a regular non-symlink file under Tier 2/3 `lib/theories/**/*.disp`, canonicalized
   inside `wt`; non-identity translators also pin `lib/theories/checker_refinement.disp` against
   the detached baseline worktree `base_wt` so `same_claim_check` cannot be tampered with).
3. Type-bound 3-phase incumbent verification (`DISP_MOD_CACHE=0` cold, `DISP_MOD_CACHE=1` clean
   cache-fill with exact `(module, decl)` parity, and `DISP_MOD_CACHE=1` true warm cache-hit):
   generates an ephemeral gate-owned `gate_bind_check.disp` outside `wt` with Tier-1a-inlined
   `gate_refines_type` that kernel-checks `Cand.<refinement_theorem>` against the exact proposed
   checker `Cand.<candidate_checker>` and Layer 1 target (`Min.check_cert` or `K.check_cert`).
   Strict 10-token `verify_ns` parsing + `wt`-anchored path matching blocks whitespace/suffix spoofs.
4. Pinned-baseline (`--baseline-root base_wt`) vs candidate-bound (`--candidate-root wt`) alternating
   AB/BA benchmarking via `scripts/bench-layer2-checker.py` scored on exact integer nanoseconds with
   strict AB/BA alternation, strict `<= 0%` unseen-domain shift gating, and enforced payback cap.
5. Optional existing-witness export smoke check (`maybe_run_witness_smoke`, triggered strictly by
   trusted gate policy, verifying symlinks + SHA-256 across `core/export_witness.py` and sibling
   exporter modules, and asserting output target parity). Candidate-bound chain compaction with
   Lean/Rocq replay remains a tracked Phase E follow-up.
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
STAGE_TAG_RE = re.compile(r"^[a-z][a-z0-9_-]{0,31}$")
UINT_RE = re.compile(r"^\d+$")
PASS_LINE_RE = re.compile(r"^PASS\s+\S+\s+\((\d+)/(\d+)\)\s*$")
WITNESS_EXPORT_RE = re.compile(
    r"^(?P<target>min|kernel)_witness exported: "
    r"hop1=(?P<hop1>[0-9a-f]+)\.\.\. "
    r"hop2=(?P<hop2>[0-9a-f]+)\.\.\. "
    r"\((?P<unique>\d+) unique nodes, (?P<shared>\d+) shared bindings, (?P<steps>\d+) trace steps\)$"
)

ALLOWED_TARGETS = frozenset({"min", "kernel"})
ALLOWED_BINDING_MODES = frozenset({"parametric", "concrete"})
ALLOWED_BENCHMARK_PRESETS = frozenset({
    "layer2_trie_small",
    "layer2_trie_scale",
    "layer2_trie_all",
})

# Untrusted proposals may never inject commands, self-grade thresholds, or pick custom SameClaim predicates.
FORBIDDEN_PROPOSAL_FIELDS = frozenset({
    "cmd",
    "command",
    "heldout_cmd",
    "shift_cmd",
    "bench_cmd",
    "shell",
    "pairs",
    "min_pairs",
    "min_gain_pct",
    "min_win_ratio",
    "max_shift_regression_pct",
    "max_payback_runs",
    "compact_witness",
    "run_witness_smoke",
    "chain_hops",
    "max_chain_hops",
    "same_claim",
})

WITNESS_EXPORTER_FILES = (
    "core/export_witness.py",
    "core/export.py",
    "core/export_min.py",
    "core/lift.py",
    "core/fast_lift.py",
)

WITNESS_BUNDLE_SPECS = (
    "lib/theories/auto.disp",
    "lib/theories/witness_bundle.disp",
    "lib/theories/trace_cert.disp",
    "lib/theories/min_witness_bundle.disp",
    "lib/theories/min_trace_cert.disp",
)

FROZEN_BENCH_SPECS = (
    "lib/theories/rule_elim_bench.disp",
    "lib/theories/prod_translator.disp",
    *WITNESS_BUNDLE_SPECS,
)

TRUSTED_SAME_CLAIM_SPEC = "lib/theories/checker_refinement.disp"

DEFAULT_CHECKER_POLICY: dict[str, Any] = {
    "pairs": 5,
    "min_gain_pct": 5.0,
    "min_win_ratio": 0.8,
    "max_shift_regression_pct": 0.0,
    "max_payback_runs": 500.0,
    "run_witness_smoke": False,
    "benchmark_preset": None,
}


def _validate_theories_disp_path(raw: Any, field: str) -> str:
    if not isinstance(raw, str) or not raw:
        raise ValueError(f"{field} must be a non-empty repo-relative .disp path")
    if any(ord(ch) < 32 or ord(ch) == 127 or ch.isspace() for ch in raw):
        raise ValueError(f"{field} must not contain control characters or whitespace: {raw!r}")
    if raw.startswith(("/", "\\")) or '"' in raw or "'" in raw or "\\" in raw:
        raise ValueError(f"{field} must be a clean repo-relative path: {raw!r}")
    norm = posixpath.normpath(raw)
    while norm.startswith("./"):
        norm = norm[2:]
    if norm == ".." or norm.startswith("../"):
        raise ValueError(f"{field} escapes repository root: {raw!r}")
    if not (norm.startswith("lib/theories/") and norm.endswith(".disp")):
        raise ValueError(f"{field} must reside under lib/theories/**/*.disp: {norm!r}")
    cls = classify_diff_paths([norm], from_worker=True)
    if cls["blocked"] or cls["human_merge_required"]:
        raise ValueError(f"{field} rejected by trust-tier policy: {norm!r}")
    return norm


def _assert_regular_in_worktree(wt: Path, rel: str, label: str) -> Path:
    """Reject symlinks along every path component and verify canonical containment inside `wt`."""
    wt_res = wt.resolve()
    parts = [p for p in rel.split("/") if p]
    if not parts or any(p in (".", "..") for p in parts):
        raise ValueError(f"{label} invalid relative path: {rel!r}")
    cur = wt
    for part in parts:
        cur = cur / part
        if cur.is_symlink():
            raise ValueError(f"{label} symlink forbidden: {rel!r}")
    if not cur.is_file():
        raise ValueError(f"{label} missing regular file: {rel!r}")
    resolved = cur.resolve()
    try:
        resolved.relative_to(wt_res)
    except ValueError as exc:
        raise ValueError(f"{label} escapes worktree root: {rel!r}") from exc
    return resolved


def load_checker_policy(cfg: dict[str, Any] | None = None) -> dict[str, Any]:
    """Load and validate trusted gate-side checker admission thresholds from gate config."""
    cfg_map = cfg if cfg is not None else {}
    if not isinstance(cfg_map, dict):
        raise ValueError("trusted gate config must be a JSON object")
    if "checker_policy" in cfg_map and cfg_map["checker_policy"] is not None:
        raw = cfg_map["checker_policy"]
        if not isinstance(raw, dict):
            raise ValueError("checker_policy in trusted gate config must be a JSON object")
    else:
        raw = {}
    merged = {**DEFAULT_CHECKER_POLICY, **raw}

    pairs = merged["pairs"]
    if isinstance(pairs, bool) or not isinstance(pairs, int) or not (2 <= pairs <= 50):
        raise ValueError(f"checker_policy.pairs must be an integer in 2..50, got {pairs!r}")

    min_gain_pct = merged["min_gain_pct"]
    if isinstance(min_gain_pct, bool) or not isinstance(min_gain_pct, (int, float)) or not math.isfinite(min_gain_pct) or min_gain_pct <= 0.0:
        raise ValueError(f"checker_policy.min_gain_pct must be > 0.0, got {min_gain_pct!r}")

    min_win_ratio = merged["min_win_ratio"]
    if isinstance(min_win_ratio, bool) or not isinstance(min_win_ratio, (int, float)) or not math.isfinite(min_win_ratio) or not (0.5 < min_win_ratio <= 1.0):
        raise ValueError(f"checker_policy.min_win_ratio must be in (0.5, 1.0], got {min_win_ratio!r}")

    max_shift_regression_pct = merged["max_shift_regression_pct"]
    if (
        isinstance(max_shift_regression_pct, bool)
        or not isinstance(max_shift_regression_pct, (int, float))
        or not math.isfinite(max_shift_regression_pct)
        or max_shift_regression_pct > 0.0
    ):
        raise ValueError(f"checker_policy.max_shift_regression_pct must be <= 0.0, got {max_shift_regression_pct!r}")

    max_payback_runs = merged["max_payback_runs"]
    if max_payback_runs is not None:
        if isinstance(max_payback_runs, bool) or not isinstance(max_payback_runs, (int, float)) or not math.isfinite(max_payback_runs) or max_payback_runs <= 0.0:
            raise ValueError(f"checker_policy.max_payback_runs must be > 0.0 or null, got {max_payback_runs!r}")
        max_payback_runs = float(max_payback_runs)

    run_witness_smoke = merged["run_witness_smoke"]
    if not isinstance(run_witness_smoke, bool):
        raise ValueError(f"checker_policy.run_witness_smoke must be a boolean, got {run_witness_smoke!r}")

    benchmark_preset = merged.get("benchmark_preset")
    if benchmark_preset is not None:
        if not isinstance(benchmark_preset, str) or benchmark_preset not in ALLOWED_BENCHMARK_PRESETS:
            raise ValueError(
                f"checker_policy.benchmark_preset must be one of {sorted(ALLOWED_BENCHMARK_PRESETS)} or null, got {benchmark_preset!r}"
            )

    return {
        "pairs": pairs,
        "min_gain_pct": float(min_gain_pct),
        "min_win_ratio": float(min_win_ratio),
        "max_shift_regression_pct": float(max_shift_regression_pct),
        "max_payback_runs": max_payback_runs,
        "run_witness_smoke": run_witness_smoke,
        "benchmark_preset": benchmark_preset,
    }


def validate_checker_proposal(raw: Any) -> dict[str, Any]:
    """Validate and normalize an untrusted Phase E Layer 2 checker-proposal manifest."""
    if not isinstance(raw, dict):
        raise ValueError("checker proposal manifest must be a JSON object")
    schema = raw.get("schema")
    if isinstance(schema, bool) or not isinstance(schema, int) or schema != 1:
        raise ValueError(f"unsupported checker proposal schema: {schema!r} (expected integer 1)")

    for forbidden in sorted(FORBIDDEN_PROPOSAL_FIELDS):
        if forbidden in raw:
            raise ValueError(f"field {forbidden!r} is forbidden in untrusted checker proposals (controlled by trusted gate policy)")

    proposal_id = raw.get("proposal_id")
    if not isinstance(proposal_id, str) or not PROPOSAL_ID_RE.match(proposal_id):
        raise ValueError(f"invalid proposal_id: {proposal_id!r}")

    module = _validate_theories_disp_path(raw.get("module"), "module")
    test_module = _validate_theories_disp_path(raw.get("test_module"), "test_module")
    if module == test_module:
        raise ValueError("test_module must be a separate driver importing module (annotations in root files are not verified)")

    candidate_checker = raw.get("candidate_checker")
    if not isinstance(candidate_checker, str) or not DISP_IDENT_RE.match(candidate_checker):
        raise ValueError(f"invalid candidate_checker identifier: {candidate_checker!r}")

    binding_mode = raw.get("binding_mode", "parametric")
    if not isinstance(binding_mode, str) or binding_mode not in ALLOWED_BINDING_MODES:
        raise ValueError(f"invalid binding_mode {binding_mode!r}; expected one of {sorted(ALLOWED_BINDING_MODES)}")

    translator = raw.get("translator")
    if translator is not None:
        if not isinstance(translator, str) or not DISP_IDENT_RE.match(translator):
            raise ValueError(f"invalid translator identifier: {translator!r}")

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

    return {
        "schema": 1,
        "proposal_id": proposal_id,
        "module": module,
        "test_module": test_module,
        "candidate_checker": candidate_checker,
        "binding_mode": binding_mode,
        "translator": translator,
        "refinement_theorem": refinement_theorem,
        "target": target,
        "benchmark_preset": benchmark_preset,
    }


def load_checker_proposal(path: Path) -> dict[str, Any]:
    raw = json.loads(path.read_text(encoding="utf-8"))
    return validate_checker_proposal(raw)


def _sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as f:
        for chunk in iter(lambda: f.read(65536), b""):
            h.update(chunk)
    return h.hexdigest()


def validate_checker_worktree_scope(
    proposal: dict[str, Any],
    *,
    changed: list[str],
    wt: Path,
    base_wt: Path,
    dry_run_main: bool = False,
) -> dict[str, Any]:
    """Enforce checker-profile scope on the ENTIRE diff (independently of `--from-worker`) and canonical file containment."""
    if not dry_run_main:
        for p in changed:
            try:
                norm = _validate_theories_disp_path(p, "changed_path")
            except ValueError as exc:
                return {"ok": False, "reason": f"checker_scope_violation:{exc}"}
            if (wt / norm).exists() or (wt / norm).is_symlink():
                try:
                    _assert_regular_in_worktree(wt, norm, "changed_path")
                except ValueError as exc:
                    return {"ok": False, "reason": f"checker_scope_violation:{exc}"}

    try:
        mod_path = _assert_regular_in_worktree(wt, proposal["module"], "module")
        test_path = _assert_regular_in_worktree(wt, proposal["test_module"], "test_module")
    except ValueError as exc:
        return {"ok": False, "reason": f"checker_file_invalid:{exc}"}

    # Freeze benchmark workload fixtures and witness bundle inputs against `base_wt` so candidates
    # cannot replace measured production certificates or witness inputs inside `wt`.
    for spec_rel in FROZEN_BENCH_SPECS:
        if not (base_wt / spec_rel).exists():
            continue
        try:
            wt_spec = _assert_regular_in_worktree(wt, spec_rel, f"bench_spec:{spec_rel}")
            base_spec = _assert_regular_in_worktree(base_wt, spec_rel, f"base_bench_spec:{spec_rel}")
        except ValueError as exc:
            return {"ok": False, "reason": f"frozen_bench_spec_invalid:{exc}"}
        if _sha256_file(wt_spec) != _sha256_file(base_spec):
            return {"ok": False, "reason": f"frozen_bench_spec_modified:{spec_rel}"}

    # Non-identity translators bind against the canonical `same_claim_check` in `checker_refinement.disp`;
    # forbid tampering with that spec relative to the pinned baseline worktree.
    if proposal["translator"] is not None:
        try:
            wt_spec = _assert_regular_in_worktree(wt, TRUSTED_SAME_CLAIM_SPEC, "same_claim_spec")
            base_spec = _assert_regular_in_worktree(base_wt, TRUSTED_SAME_CLAIM_SPEC, "base_same_claim_spec")
        except ValueError as exc:
            return {"ok": False, "reason": f"same_claim_spec_invalid:{exc}"}
        if _sha256_file(wt_spec) != _sha256_file(base_spec):
            return {"ok": False, "reason": f"same_claim_spec_modified:{TRUSTED_SAME_CLAIM_SPEC}"}

    return {
        "ok": True,
        "reason": "",
        "module_sha256": _sha256_file(mod_path),
        "test_module_sha256": _sha256_file(test_path),
    }


def parse_verify_ns_decls(stderr_text: str) -> list[tuple[str, str]]:
    """Strictly parse 10-token `verify_ns <path> <decl> <t0> <t_s> <t_i> <t_d> <n_deps> <extra> <stage>` records."""
    out: list[tuple[str, str]] = []
    for ln in stderr_text.splitlines():
        if not ln.startswith("verify_ns "):
            continue
        parts = ln.split()
        if len(parts) != 10 or parts[0] != "verify_ns":
            continue
        mod_path, decl_name = parts[1], parts[2]
        if not DISP_IDENT_RE.match(decl_name):
            continue
        if not all(UINT_RE.match(tok) for tok in parts[3:9]):
            continue
        if not STAGE_TAG_RE.match(parts[9]):
            continue
        out.append((mod_path, decl_name))
    return out


def _canon_observed_path(observed_path: str, wt: Path) -> str:
    norm = posixpath.normpath(observed_path.replace("\\", "/"))
    while norm.startswith("./"):
        norm = norm[2:]
    wt_prefix = wt.resolve().as_posix().rstrip("/") + "/"
    if norm.startswith(wt_prefix):
        return norm[len(wt_prefix):]
    return norm


def _module_path_matches(observed_path: str, expected: str | Path, wt: Path) -> bool:
    obs = posixpath.normpath(observed_path.replace("\\", "/"))
    while obs.startswith("./"):
        obs = obs[2:]
    if isinstance(expected, Path):
        exp_abs = expected.resolve().as_posix()
        return obs == exp_abs
    exp = posixpath.normpath(expected.replace("\\", "/"))
    while exp.startswith("./"):
        exp = exp[2:]
    exp_abs = (wt.resolve() / exp).as_posix()
    return obs == exp or obs == exp_abs


def theorem_was_verified(stderr_text: str, expected: str | Path, theorem_name: str, *, wt: Path) -> bool:
    """Return True iff `theorem_name` appeared on a valid 10-token `verify_ns` line for exact `expected`."""
    for mod_path, decl_name in parse_verify_ns_decls(stderr_text):
        if decl_name == theorem_name and _module_path_matches(mod_path, expected, wt):
            return True
    return False


def _parse_pass_summary(stdout_text: str) -> tuple[int, int] | None:
    for ln in reversed(stdout_text.splitlines()):
        m = PASS_LINE_RE.match(ln.strip())
        if m:
            return (int(m.group(1)), int(m.group(2)))
    return None


def build_binding_check_sources(proposal: dict[str, Any]) -> tuple[str, str]:
    """Build gate-owned `gate_bind_check.disp` (Tier-1a-inlined `gate_refines_type`) and its test driver."""
    mod = proposal["module"]
    cand = proposal["candidate_checker"]
    thm = proposal["refinement_theorem"]
    translator = proposal["translator"]
    target = proposal["target"]
    binding_mode = proposal["binding_mode"]

    lines = [
        "// Gate-generated refinement binding check (ephemeral, outside candidate diff).",
        'open use "lib/surface.disp"',
        'open use "core/primitives.disp"',
        'open use "core/kernel.disp"',
    ]
    if target == "min":
        lines.append('raw let GateMin := use raw "core/min_kernel.disp"')
    else:
        lines.append('let GateKernel := use "core/kernel.disp"')
    if translator is not None:
        lines.append(f'let TrustedSpec := use "{TRUSTED_SAME_CLAIM_SPEC}"')
    lines.append(f'let Cand := use "{mod}"')
    lines.extend([
        "",
        "// Canonical RefinesType inlined directly from frozen Tier 1a core/ combinators.",
        "let gate_tS := {a, b} => t(t(a), b)",
        "let gate_refines_rhs := {M, D, sc} =>",
        "\tgate_tS(compose(Pair, compose(Data, delayed(compose(M, D)))),",
        "\t\tcompose(Data, delayed(gate_tS(sc, D))))",
        "let gate_refines_fam := {M, F, D, sc} =>",
        "\tgate_tS(compose(Pi, compose(Data, delayed(F))),",
        "\t\tcompose(t(t), gate_refines_rhs(M, D, sc)))",
        "let gate_refines_type := {M, F, D, sc} => Pi(Tree, gate_refines_fam(M, F, D, sc))",
        "",
    ])

    d_expr = f"Cand.{translator}" if translator is not None else "id_comb"
    sc_expr = "TrustedSpec.same_claim_check" if translator is not None else "tree_eq"

    if binding_mode == "parametric":
        lines.extend([
            "gate_bound_refinement : {M : Tree -> Tree} ->",
            f"\tgate_refines_type(M, Cand.{cand}(M), {d_expr}, {sc_expr}) :=",
            f"\tCand.{thm}",
        ])
    else:
        target_expr = "GateMin.check_cert" if target == "min" else "GateKernel.check_cert"
        lines.extend([
            f"gate_bound_refinement : gate_refines_type({target_expr}, Cand.{cand}, {d_expr}, {sc_expr}) :=",
            f"\tCand.{thm}",
        ])

    check_src = "\n".join(lines) + "\n"
    driver_tpl = 'open use "lib/surface.disp"\nopen use "{bind_check_path}"\ntest true = true\n'
    return check_src, driver_tpl


def verify_checker_proposal(
    proposal: dict[str, Any],
    *,
    wt: Path,
    incumbent: Path,
    env: dict[str, str],
    prefix: list[str],
    run_step_fn: Callable[..., tuple[int, str, str]],
    cache_dir: Path,
    bind_dir: Path | None = None,
    timeout_s: int = 900,
) -> dict[str, Any]:
    """Run 3-phase verification (uncached cold, clean cache-fill, true warm cache-hit) plus kernel type-binding."""
    test_mod = proposal["test_module"]
    mod = proposal["module"]
    thm = proposal["refinement_theorem"]

    try:
        _assert_regular_in_worktree(wt, mod, "module")
        _assert_regular_in_worktree(wt, test_mod, "test_module")
    except ValueError as exc:
        return {"ok": False, "reason": f"checker_file_invalid:{exc}", "logs": []}

    cache_dir.mkdir(parents=True, exist_ok=True)
    effective_bind_dir = (bind_dir if bind_dir is not None else cache_dir.parent / "checker-bind").resolve()
    effective_bind_dir.mkdir(parents=True, exist_ok=True)

    check_src, driver_tpl = build_binding_check_sources(proposal)
    bind_check_path = (effective_bind_dir / "gate_bind_check.disp").resolve()
    bind_driver_path = (effective_bind_dir / "gate_bind_driver.disp").resolve()
    bind_check_path.write_text(check_src, encoding="utf-8")
    bind_driver_path.write_text(driver_tpl.format(bind_check_path=bind_check_path.as_posix()), encoding="utf-8")

    logs: list[str] = []

    def _canon_decls(stderr_text: str) -> list[tuple[str, str]]:
        return [(_canon_observed_path(p, wt), d) for p, d in parse_verify_ns_decls(stderr_text)]

    # Phase 1: Uncached cold verification (test_module + gate-owned binding driver).
    cold_env = dict(env, DISP_MOD_CACHE="0", DISP_MOD_CACHE_DIR=str(cache_dir))
    tc0 = time.monotonic()
    rc_ct, out_ct, err_ct = run_step_fn(
        [str(incumbent), "test", "--verify", "--profile", test_mod],
        cwd=wt,
        env=cold_env,
        timeout_s=timeout_s,
        prefix=prefix,
    )
    rc_cb, out_cb, err_cb = (0, "", "")
    if rc_ct == 0:
        rc_cb, out_cb, err_cb = run_step_fn(
            [str(incumbent), "test", "--verify", "--profile", str(bind_driver_path)],
            cwd=wt,
            env=cold_env,
            timeout_s=timeout_s,
            prefix=prefix,
        )
    cold_s = time.monotonic() - tc0
    logs.append(f"=== checker_verify_cold_test:{test_mod} (rc={rc_ct}) ===\n{out_ct[-1500:]}\n{err_ct[-1500:]}")
    if rc_ct != 0:
        return {"ok": False, "reason": f"checker_cold_verify_failed:{test_mod}", "cold_verify_s": round(cold_s, 3), "logs": logs}
    logs.append(f"=== checker_verify_cold_bind (rc={rc_cb}) ===\n{out_cb[-1500:]}\n{err_cb[-1500:]}")
    if rc_cb != 0:
        return {"ok": False, "reason": f"refinement_binding_failed:{mod}:{thm}", "cold_verify_s": round(cold_s, 3), "logs": logs}

    cold_test_decls = _canon_decls(err_ct)
    cold_bind_decls = _canon_decls(err_cb)
    cold_pass = _parse_pass_summary(out_ct)
    if cold_pass is None or cold_pass[0] <= 0 or cold_pass[0] != cold_pass[1]:
        return {
            "ok": False,
            "reason": f"checker_missing_pass_summary:{test_mod}",
            "cold_verify_s": round(cold_s, 3),
            "logs": logs,
        }

    if not theorem_was_verified(err_ct, mod, thm, wt=wt):
        return {
            "ok": False,
            "reason": f"refinement_theorem_not_verified:{mod}:{thm}",
            "cold_verify_s": round(cold_s, 3),
            "cold_decls": len(cold_test_decls),
            "logs": logs,
        }
    if not theorem_was_verified(err_cb, bind_check_path, "gate_bound_refinement", wt=wt):
        return {
            "ok": False,
            "reason": f"refinement_binding_not_verified:{mod}:{thm}",
            "cold_verify_s": round(cold_s, 3),
            "logs": logs,
        }

    # Phase 2: Clean cache-enabled fill on empty `cache_dir`; must match cold declaration identities 1:1.
    fill_env = dict(env, DISP_MOD_CACHE="1", DISP_MOD_CACHE_DIR=str(cache_dir))
    tf0 = time.monotonic()
    rc_ft, out_ft, err_ft = run_step_fn(
        [str(incumbent), "test", "--verify", "--profile", test_mod],
        cwd=wt,
        env=fill_env,
        timeout_s=timeout_s,
        prefix=prefix,
    )
    rc_fb, out_fb, err_fb = (0, "", "")
    if rc_ft == 0:
        rc_fb, out_fb, err_fb = run_step_fn(
            [str(incumbent), "test", "--verify", "--profile", str(bind_driver_path)],
            cwd=wt,
            env=fill_env,
            timeout_s=timeout_s,
            prefix=prefix,
        )
    fill_s = time.monotonic() - tf0
    logs.append(f"=== checker_verify_fill_test:{test_mod} (rc={rc_ft}) ===\n{out_ft[-1500:]}\n{err_ft[-1500:]}")
    if rc_ft != 0:
        return {
            "ok": False,
            "reason": f"checker_fill_verify_failed:{test_mod}",
            "cold_verify_s": round(cold_s, 3),
            "fill_verify_s": round(fill_s, 3),
            "logs": logs,
        }
    logs.append(f"=== checker_verify_fill_bind (rc={rc_fb}) ===\n{out_fb[-1500:]}\n{err_fb[-1500:]}")
    if rc_fb != 0:
        return {
            "ok": False,
            "reason": f"refinement_fill_binding_failed:{mod}:{thm}",
            "cold_verify_s": round(cold_s, 3),
            "fill_verify_s": round(fill_s, 3),
            "logs": logs,
        }

    fill_test_decls = _canon_decls(err_ft)
    fill_pass = _parse_pass_summary(out_ft)
    if fill_pass != cold_pass:
        return {
            "ok": False,
            "reason": f"checker_fill_pass_mismatch:{test_mod} ({cold_pass}!={fill_pass})",
            "cold_verify_s": round(cold_s, 3),
            "fill_verify_s": round(fill_s, 3),
            "logs": logs,
        }
    if fill_test_decls != cold_test_decls:
        return {
            "ok": False,
            "reason": f"checker_decl_identity_mismatch:{test_mod} ({len(cold_test_decls)} vs {len(fill_test_decls)})",
            "cold_verify_s": round(cold_s, 3),
            "fill_verify_s": round(fill_s, 3),
            "logs": logs,
        }
    if not theorem_was_verified(err_fb, bind_check_path, "gate_bound_refinement", wt=wt):
        return {
            "ok": False,
            "reason": f"refinement_binding_missing_fill:{mod}:{thm}",
            "cold_verify_s": round(cold_s, 3),
            "fill_verify_s": round(fill_s, 3),
            "logs": logs,
        }

    # Phase 3: True warm cache-hit on the populated `cache_dir`; cached imports omit re-emitted `verify_ns`.
    tw0 = time.monotonic()
    rc_wt, out_wt, err_wt = run_step_fn(
        [str(incumbent), "test", "--verify", "--profile", test_mod],
        cwd=wt,
        env=fill_env,
        timeout_s=timeout_s,
        prefix=prefix,
    )
    warm_s = time.monotonic() - tw0
    logs.append(f"=== checker_verify_warm_hit:{test_mod} (rc={rc_wt}) ===\n{out_wt[-1500:]}\n{err_wt[-1500:]}")
    if rc_wt != 0:
        return {
            "ok": False,
            "reason": f"checker_warm_hit_failed:{test_mod}",
            "cold_verify_s": round(cold_s, 3),
            "fill_verify_s": round(fill_s, 3),
            "warm_verify_s": round(warm_s, 3),
            "logs": logs,
        }

    warm_test_decls = _canon_decls(err_wt)
    warm_pass = _parse_pass_summary(out_wt)
    if warm_pass != cold_pass:
        return {
            "ok": False,
            "reason": f"checker_warm_pass_mismatch:{test_mod} ({cold_pass}!={warm_pass})",
            "cold_verify_s": round(cold_s, 3),
            "fill_verify_s": round(fill_s, 3),
            "warm_verify_s": round(warm_s, 3),
            "logs": logs,
        }
    warm_reused_cache = len(warm_test_decls) < len(fill_test_decls) if fill_test_decls else True
    if not warm_reused_cache:
        return {
            "ok": False,
            "reason": f"checker_warm_cache_not_reused:{test_mod}",
            "cold_verify_s": round(cold_s, 3),
            "fill_verify_s": round(fill_s, 3),
            "warm_verify_s": round(warm_s, 3),
            "logs": logs,
        }

    return {
        "ok": True,
        "reason": "",
        "cold_verify_s": round(cold_s, 3),
        "fill_verify_s": round(fill_s, 3),
        "warm_verify_s": round(warm_s, 3),
        "checked_decls": len(cold_test_decls),
        "bind_checked_decls": len(cold_bind_decls),
        "warm_reused_cache": warm_reused_cache,
        "bound_refinement_verified": True,
        "verified_theorem": f"{mod}:{thm}",
        "logs": logs,
    }


def _extract_pair_ns(pair: dict[str, Any], label: str, idx: int) -> tuple[int | float, int | float, bool]:
    """Extract exact integer nanoseconds when present, falling back to unrounded positive finite floats (ms -> ns)."""
    if "baseline_ns" in pair or "candidate_ns" in pair:
        b = pair.get("baseline_ns")
        c = pair.get("candidate_ns")
        for k, v in (("baseline_ns", b), ("candidate_ns", c)):
            if isinstance(v, bool) or not isinstance(v, int) or v <= 0:
                raise ValueError(f"{label}[{idx}].{k} must be a positive integer, got {v!r}")
        return b, c, True
    b = pair.get("baseline_ms")
    c = pair.get("candidate_ms")
    for k, v in (("baseline_ms", b), ("candidate_ms", c)):
        if isinstance(v, bool) or not isinstance(v, (int, float)) or not math.isfinite(v) or v <= 0.0:
            raise ValueError(f"{label}[{idx}].{k} must be a finite number > 0, got {v!r}")
    return float(b) * 1e6, float(c) * 1e6, False


def _validate_pairs(pairs: list[dict[str, Any]], label: str, *, min_pairs: int = 2) -> tuple[list[float], list[float], list[float], int]:
    req_pairs = max(2, int(min_pairs))
    if not isinstance(pairs, list) or len(pairs) < req_pairs:
        raise ValueError(f"{label} requires at least {req_pairs} strictly alternating AB/BA pairs")
    deltas: list[float] = []
    gains: list[float] = []
    saved_ns: list[float] = []
    wins = 0
    prev_order: str | None = None
    for idx, p in enumerate(pairs):
        if not isinstance(p, dict):
            raise ValueError(f"{label}[{idx}] must be an object")
        order = p.get("order")
        if order not in ("AB", "BA"):
            raise ValueError(f"{label}[{idx}].order must be 'AB' or 'BA', got {order!r}")
        if prev_order is not None and order == prev_order:
            raise ValueError(f"{label} must strictly alternate AB and BA (repeated {order!r} at index {idx})")
        prev_order = order
        base_ns, cand_ns, _is_int = _extract_pair_ns(p, label, idx)
        delta_pct = (cand_ns - base_ns) / base_ns * 100.0
        deltas.append(delta_pct)
        gains.append(-delta_pct)
        saved_ns.append(float(base_ns - cand_ns))
        if cand_ns < base_ns:
            wins += 1
    return deltas, gains, saved_ns, wins


def score_checker_benchmarks(
    *,
    heldout_pairs: list[dict[str, Any]],
    shift_pairs: list[dict[str, Any]],
    min_pairs: int = 2,
    min_gain_pct: float = 5.0,
    min_win_ratio: float = 0.8,
    max_shift_regression_pct: float = 0.0,
    verify_cost_s: float = 0.0,
    max_payback_runs: float | None = 500.0,
) -> dict[str, Any]:
    """Score strictly alternating AB/BA held-out gains, exact <= 0% shift gate, and payback cap."""
    if max_shift_regression_pct > 0.0:
        raise ValueError(f"max_shift_regression_pct must be <= 0.0, got {max_shift_regression_pct!r}")
    if min_pairs < 2:
        raise ValueError(f"min_pairs must be >= 2, got {min_pairs!r}")

    h_deltas, h_gains, h_saved_ns, h_wins = _validate_pairs(heldout_pairs, "heldout_pairs", min_pairs=min_pairs)
    s_deltas, _s_gains, _s_saved_ns, s_wins = _validate_pairs(shift_pairs, "shift_pairs", min_pairs=min_pairs)

    n_heldout = len(heldout_pairs)
    n_shift = len(shift_pairs)
    median_delta_pct = float(statistics.median(h_deltas))
    median_gain_pct = float(statistics.median(h_gains))
    win_ratio = h_wins / n_heldout
    required_wins = math.ceil(min_win_ratio * n_heldout - 1e-12)
    median_shift_delta_pct = float(statistics.median(s_deltas))
    median_saved_s = float(statistics.median(h_saved_ns)) / 1e9
    payback_runs = (verify_cost_s / median_saved_s) if (verify_cost_s > 0.0 and median_saved_s > 0.0) else None

    heldout_ok = (median_gain_pct >= min_gain_pct) and (h_wins >= required_wins)
    shift_ok = median_shift_delta_pct <= max_shift_regression_pct
    payback_ok = True
    if verify_cost_s > 0.0 and max_payback_runs is not None:
        payback_ok = (payback_runs is not None) and (payback_runs <= max_payback_runs)

    reason = ""
    if not heldout_ok:
        if median_gain_pct < min_gain_pct:
            reason = f"heldout_gain_below_threshold ({median_gain_pct:.4f}% < {min_gain_pct:.4f}%)"
        else:
            reason = f"heldout_wins_below_threshold ({h_wins}/{n_heldout} < {required_wins}/{n_heldout})"
    elif not shift_ok:
        reason = f"unseen_shift_regression ({median_shift_delta_pct:+.6f}% > {max_shift_regression_pct:+.6f}%)"
    elif not payback_ok:
        reason = f"payback_exceeds_limit ({payback_runs} > {max_payback_runs})"

    return {
        "ok": heldout_ok and shift_ok and payback_ok,
        "reason": reason,
        "heldout": {
            "pairs": n_heldout,
            "wins": h_wins,
            "required_wins": required_wins,
            "win_ratio": round(win_ratio, 4),
            "median_delta_pct": round(median_delta_pct, 4),
            "median_gain_pct": round(median_gain_pct, 4),
            "ok": heldout_ok,
        },
        "shift": {
            "pairs": n_shift,
            "wins": s_wins,
            "median_delta_pct": round(median_shift_delta_pct, 6),
            "max_regression_pct": round(max_shift_regression_pct, 6),
            "ok": shift_ok,
        },
        "payback_runs": round(payback_runs, 2) if payback_runs is not None else None,
        "max_payback_runs": max_payback_runs,
        "payback_ok": payback_ok,
    }


def run_checker_benchmark(
    proposal: dict[str, Any],
    *,
    wt: Path,
    base_wt: Path,
    incumbent: Path,
    env: dict[str, str],
    prefix: list[str],
    run_step_fn: Callable[..., tuple[int, str, str]],
    policy: dict[str, Any] | None = None,
    verify_cost_s: float = 0.0,
    timeout_s: int = 600,
) -> dict[str, Any]:
    """Execute `bench-layer2-checker.py` with pinned baseline (`base_wt`) vs candidate (`wt`, `module`, `candidate_checker`)."""
    pol = load_checker_policy({"checker_policy": policy}) if policy is not None else dict(DEFAULT_CHECKER_POLICY)
    bench_script = (ROOT / "scripts/bench-layer2-checker.py").resolve()
    if not bench_script.is_file():
        return {"ok": False, "reason": f"missing_benchmark_harness:{bench_script}", "logs": []}

    effective_preset = pol.get("benchmark_preset") or proposal["benchmark_preset"]
    cmd = [
        sys.executable,
        str(bench_script),
        "--compiler",
        str(incumbent),
        "--baseline-root",
        str(base_wt),
        "--candidate-root",
        str(wt),
        "--target",
        proposal["target"],
        "--candidate-module",
        proposal["module"],
        "--candidate-symbol",
        proposal["candidate_checker"],
        "--binding-mode",
        proposal["binding_mode"],
        "--preset",
        effective_preset,
        "--pairs",
        str(pol["pairs"]),
        "--json",
    ]
    rc, out, err = run_step_fn(cmd, cwd=wt, env=env, timeout_s=timeout_s, prefix=prefix)
    logs = [f"=== checker_bench:{effective_preset} (rc={rc}) ===\n{out[-2000:]}\n{err[-2000:]}"]
    if rc != 0:
        return {"ok": False, "reason": f"checker_bench_failed (rc={rc})", "logs": logs}

    try:
        payload = json.loads(out)
        if payload.get("target") != proposal["target"]:
            raise ValueError(f"benchmark target mismatch: {payload.get('target')!r} != {proposal['target']!r}")
        if payload.get("candidate_module") != proposal["module"] or payload.get("candidate_symbol") != proposal["candidate_checker"]:
            raise ValueError("benchmark candidate identity mismatch")
        scored = score_checker_benchmarks(
            heldout_pairs=payload["heldout_pairs"],
            shift_pairs=payload["shift_pairs"],
            min_pairs=pol["pairs"],
            min_gain_pct=pol["min_gain_pct"],
            min_win_ratio=pol["min_win_ratio"],
            max_shift_regression_pct=pol["max_shift_regression_pct"],
            verify_cost_s=verify_cost_s,
            max_payback_runs=pol["max_payback_runs"],
        )
    except (json.JSONDecodeError, KeyError, ValueError) as exc:
        return {"ok": False, "reason": f"checker_bench_invalid_output:{exc}", "logs": logs}

    scored["logs"] = logs
    scored["preset"] = effective_preset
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


def maybe_run_witness_smoke(
    proposal: dict[str, Any],
    *,
    wt: Path,
    incumbent: Path,
    env: dict[str, str],
    prefix: list[str],
    run_step_fn: Callable[..., tuple[int, str, str]],
    base_wt: Path | None = None,
    policy: dict[str, Any] | None = None,
    no_lift: bool = False,
    timeout_s: int = 300,
) -> dict[str, Any]:
    """Run existing Layer 1 witness-export smoke check inside `wt` when enabled by trusted policy.

    Note: `core/export_witness.py` exports the repository's fixed 2-hop bundles (not candidate-specific
    chains). Triggering is controlled strictly by trusted gate policy, never by the untrusted manifest.
    """
    pol = load_checker_policy({"checker_policy": policy}) if policy is not None else dict(DEFAULT_CHECKER_POLICY)
    if not pol["run_witness_smoke"]:
        return {"ran": False, "ok": True, "reason": "", "logs": []}

    trusted_base = base_wt if base_wt is not None else ROOT
    for rel in WITNESS_EXPORTER_FILES:
        try:
            wt_file = _assert_regular_in_worktree(wt, rel, f"wt:{rel}")
            trusted_file = _assert_regular_in_worktree(ROOT, rel, f"trusted:{rel}")
        except ValueError as exc:
            return {"ran": True, "ok": False, "reason": f"witness_exporter_invalid:{exc}", "logs": []}
        if _sha256_file(wt_file) != _sha256_file(trusted_file):
            return {"ran": True, "ok": False, "reason": f"witness_exporter_tampered:{rel}", "logs": []}

    for rel in WITNESS_BUNDLE_SPECS:
        try:
            wt_bundle = _assert_regular_in_worktree(wt, rel, f"wt:{rel}")
            base_bundle = _assert_regular_in_worktree(trusted_base, rel, f"base:{rel}")
        except ValueError as exc:
            return {"ran": True, "ok": False, "reason": f"witness_bundle_invalid:{exc}", "logs": []}
        if _sha256_file(wt_bundle) != _sha256_file(base_bundle):
            return {"ran": True, "ok": False, "reason": f"witness_bundle_tampered:{rel}", "logs": []}

    wt_exporter = wt / "core/export_witness.py"
    cmd = [sys.executable, str(wt_exporter), "--target", proposal["target"], "--compiler", str(incumbent)]
    if no_lift:
        cmd.append("--no-lift")
    rc, out, err = run_step_fn(cmd, cwd=wt, env=env, timeout_s=timeout_s, prefix=prefix)
    logs = [f"=== witness_export_smoke:{proposal['target']} (rc={rc}) ===\n{out[-1500:]}\n{err[-1500:]}"]
    if rc != 0:
        return {"ran": True, "ok": False, "reason": f"witness_export_smoke_failed (rc={rc})", "logs": logs}

    parsed = parse_witness_export_output(out)
    if parsed is None:
        return {"ran": True, "ok": False, "reason": "witness_export_smoke_unparseable_output", "logs": logs}
    if parsed["target"] != proposal["target"]:
        return {
            "ran": True,
            "ok": False,
            "reason": f"witness_export_target_mismatch ({parsed['target']}!={proposal['target']})",
            "logs": logs,
        }
    return {"ran": True, "ok": True, "reason": "", "summary": parsed, "logs": logs}
