#!/usr/bin/env python
"""Structured multi-model AI correctness review pipeline (Astra + Neon) for bench/suite/.

Provides:
- Content-addressed review cache keys under bench/suite/reviews/<sha>.json
- Deterministic prompt builder with structured 6-hazard checklist (with cited line numbers)
- Strict JSON payload validator & line-number verifier
- Multi-model combiner (Astra + Neon) computing inter-rater agreement and Platt-calibrated
  defect probability.
"""

from __future__ import annotations

import hashlib
import json
import math
from pathlib import Path
from typing import Any

SUITE_ROOT = Path(__file__).resolve().parents[1]
ASSURANCE_DIR = SUITE_ROOT / "assurance"
REVIEWS_DIR = SUITE_ROOT / "reviews"

PROMPT_VERSION = "v1"
REQUIRED_MODELS = ("gpt-6.3-astra", "gemini-4-neon")
HAZARD_CATEGORIES = (
    "spec_fidelity",
    "memory_ub",
    "numeric_overflow_fp",
    "edge_cases",
    "concurrency_determinism",
    "proof_completeness",
)


def _sha256_text(text: str) -> str:
    return hashlib.sha256(text.encode("utf-8")).hexdigest()


def review_cache_key(
    *,
    source_sha256: str,
    spec_sha256: str,
    oracle_sha256: str,
    backend_id: str,
    profile_name: str,
    model_id: str,
    prompt_version: str = PROMPT_VERSION,
) -> str:
    payload = "|".join(
        [
            prompt_version,
            model_id,
            backend_id,
            profile_name,
            source_sha256,
            spec_sha256,
            oracle_sha256,
        ]
    )
    return _sha256_text(payload)[:24]


def review_path(cache_key: str, reviews_dir: Path = REVIEWS_DIR) -> Path:
    return reviews_dir / f"{cache_key}.json"


def number_source_lines(source_text: str) -> str:
    return "\n".join(f"{i:4d}: {ln}" for i, ln in enumerate(source_text.splitlines(), 1))


def build_review_prompt(
    *,
    case_id: str,
    lang_id: str,
    backend_id: str,
    profile_name: str,
    track: str,
    spec_text: str,
    oracle_text: str,
    source_text: str,
    compiler_flags: list[str] | None = None,
    blind: bool = False,
) -> str:
    """Build a strict structured correctness-review prompt for Astra or Neon."""
    flags_s = " ".join(compiler_flags or []) or "(default profile)"
    header = (
        f"Case ID: {case_id}\n"
        if blind
        else f"Cell: {case_id} | Language: {lang_id} | Backend: {backend_id} | Profile: {profile_name} | Track: {track}\n"
    )
    return (
        "You are an adversarial formal-methods & compiler-correctness auditor.\n"
        "Assess the probability that this implementation contains ANY semantic bug, undefined behavior,\n"
        "memory-safety flaw, overflow/precision divergence at larger or edge inputs, concurrency bug,\n"
        "or (for verified tracks) incomplete proof / axiom / unverified wrapper gap.\n\n"
        f"{header}"
        f"Language: {lang_id} | Backend: {backend_id} | Profile: {profile_name} | Flags: {flags_s}\n\n"
        "### Task Specification\n"
        f"{spec_text.strip()}\n\n"
        "### Reference Oracle\n"
        f"```python\n{oracle_text.strip()}\n```\n\n"
        "### Implementation Under Audit (1-based line numbers)\n"
        f"```\n{number_source_lines(source_text)}\n```\n\n"
        "Return ONLY valid JSON matching this exact schema:\n"
        "{\n"
        '  "case_id": "<case_id>",\n'
        '  "p_defect": <float in [0.001, 0.999], calibrated probability of >=1 real bug/UB/spec-gap>,\n'
        '  "confidence": <float in [0.1, 1.0]>,\n'
        '  "verdict": "clean" | "minor_risk" | "likely_buggy",\n'
        '  "hazards": {\n'
        '    "spec_fidelity": <float 0..1>,\n'
        '    "memory_ub": <float 0..1>,\n'
        '    "numeric_overflow_fp": <float 0..1>,\n'
        '    "edge_cases": <float 0..1>,\n'
        '    "concurrency_determinism": <float 0..1>,\n'
        '    "proof_completeness": <float 0..1>\n'
        "  },\n"
        '  "findings": [\n'
        '    {"category": "<one of the 6 hazards>", "severity": "low"|"medium"|"high"|"critical", "line": <int 1..N>, "summary": "<concise grounded finding>"}\n'
        "  ],\n"
        '  "rationale": "<2-3 plain sentences explaining the main risk or why the code is sound>"\n'
        "}\n"
        "Rules:\n"
        "- Cite ONLY real 1-based line numbers present in the source above.\n"
        "- Do not inflate defect probability merely for stylistic issues or slowness.\n"
        "- Do catch subtle UB (signed int overflow, OOB, aliasing, uninit reads), FP reassociation\n"
        "  vs the oracle, integer wraparound at larger N, edge inputs (N=0/1/empty), and proof holes.\n"
    )


def validate_review_payload(payload: dict[str, Any], max_line: int) -> list[str]:
    """Validate structured AI review JSON and verify every cited line number exists."""
    errors: list[str] = []
    if not isinstance(payload, dict):
        return ["review payload must be a JSON object"]

    p_def = payload.get("p_defect")
    if not isinstance(p_def, (int, float)) or not (0.0 <= float(p_def) <= 1.0):
        errors.append(f"p_defect must be float in [0, 1], got {p_def!r}")

    conf = payload.get("confidence")
    if not isinstance(conf, (int, float)) or not (0.0 <= float(conf) <= 1.0):
        errors.append(f"confidence must be float in [0, 1], got {conf!r}")

    if payload.get("verdict") not in ("clean", "minor_risk", "likely_buggy"):
        errors.append(f"invalid verdict={payload.get('verdict')!r}")

    hazards = payload.get("hazards")
    if not isinstance(hazards, dict):
        errors.append("hazards must be a dict")
    else:
        for k in HAZARD_CATEGORIES:
            v = hazards.get(k)
            if not isinstance(v, (int, float)) or not (0.0 <= float(v) <= 1.0):
                errors.append(f"hazards.{k} must be float in [0, 1], got {v!r}")

    findings = payload.get("findings")
    if not isinstance(findings, list):
        errors.append("findings must be a list")
    else:
        for idx, f in enumerate(findings):
            if not isinstance(f, dict):
                errors.append(f"findings[{idx}] must be a dict")
                continue
            if f.get("category") not in HAZARD_CATEGORIES:
                errors.append(f"findings[{idx}].category invalid: {f.get('category')!r}")
            if f.get("severity") not in ("low", "medium", "high", "critical"):
                errors.append(f"findings[{idx}].severity invalid: {f.get('severity')!r}")
            ln = f.get("line")
            if not isinstance(ln, int) or ln < 1 or (max_line > 0 and ln > max_line):
                errors.append(f"findings[{idx}].line={ln!r} out of range 1..{max_line}")
            if not isinstance(f.get("summary"), str) or not f["summary"].strip():
                errors.append(f"findings[{idx}].summary must be non-empty")

    if not isinstance(payload.get("rationale"), str) or not payload["rationale"].strip():
        errors.append("rationale must be non-empty string")
    return errors


def _logit(p: float) -> float:
    pc = max(1e-5, min(1.0 - 1e-5, float(p)))
    return math.log(pc / (1.0 - pc))


def _sigmoid(x: float) -> float:
    if x >= 0:
        z = math.exp(-x)
        return 1.0 / (1.0 + z)
    z = math.exp(x)
    return z / (1.0 + z)


def apply_platt_calibration(raw_p: float, platt: dict[str, float] | None) -> float:
    """Apply Platt logistic calibration sigmoid(a * logit(p) + b) if fitted."""
    p = max(1e-4, min(1.0 - 1e-4, float(raw_p)))
    if not platt:
        return p
    a = float(platt.get("a", 1.0))
    b = float(platt.get("b", 0.0))
    return max(1e-4, min(1.0 - 1e-4, _sigmoid(a * _logit(p) + b)))


def combine_panel_reviews(
    reviews: list[dict[str, Any]],
    calibration: dict[str, Any] | None = None,
) -> dict[str, Any] | None:
    """Combine multi-model reviews (e.g. Astra + Neon) into a calibrated panel summary."""
    if not reviews:
        return None
    per_model_cal = (calibration or {}).get("per_model", {})
    cal_probs: list[float] = []
    raw_probs: list[float] = []
    models: list[str] = []
    critical_count = 0
    high_count = 0

    for rev in reviews:
        mid = str(rev.get("model_id") or "unknown")
        models.append(mid)
        rp = max(1e-4, min(1.0 - 1e-4, float(rev.get("p_defect", 0.5))))
        raw_probs.append(rp)
        platt = (per_model_cal.get(mid) or {}).get("platt")
        cal_probs.append(apply_platt_calibration(rp, platt))
        for f in rev.get("findings") or []:
            sev = f.get("severity")
            if sev == "critical":
                critical_count += 1
            elif sev == "high":
                high_count += 1

    # Combine calibrated probabilities in log-odds space (geometric mean of odds).
    mean_logit = sum(_logit(p) for p in cal_probs) / len(cal_probs)
    panel_p = _sigmoid(mean_logit)
    panel_platt = (calibration or {}).get("panel", {}).get("platt")
    if panel_platt and len(cal_probs) >= 2:
        panel_p = apply_platt_calibration(panel_p, panel_platt)

    disagreement = (max(cal_probs) - min(cal_probs)) if len(cal_probs) >= 2 else 0.25
    agreement = max(0.0, min(1.0, 1.0 - disagreement))
    is_calibrated = bool(calibration and (calibration.get("panel") or {}).get("ece") is not None)
    return {
        "models": sorted(set(models)),
        "n_models": len(set(models)),
        "raw_probs": [round(x, 4) for x in raw_probs],
        "calibrated_probs": [round(x, 4) for x in cal_probs],
        "p_defect": round(panel_p, 4),
        "disagreement": round(disagreement, 4),
        "agreement": round(agreement, 4),
        "critical_findings": critical_count,
        "high_findings": high_count,
        "calibrated": is_calibrated,
    }


def save_review(cache_key: str, record: dict[str, Any], reviews_dir: Path = REVIEWS_DIR) -> Path:
    reviews_dir.mkdir(parents=True, exist_ok=True)
    p = review_path(cache_key, reviews_dir)
    p.write_text(json.dumps(record, indent=2) + "\n", encoding="utf-8")
    return p


def load_cached_reviews(
    *,
    source_sha256: str,
    spec_sha256: str,
    oracle_sha256: str,
    backend_id: str,
    profile_name: str,
    models: tuple[str, ...] = REQUIRED_MODELS,
    reviews_dir: Path = REVIEWS_DIR,
    source_fallback_index: dict[tuple[str, str], dict[str, Any]] | None = None,
) -> list[dict[str, Any]]:
    out: list[dict[str, Any]] = []
    for mid in models:
        k = review_cache_key(
            source_sha256=source_sha256,
            spec_sha256=spec_sha256,
            oracle_sha256=oracle_sha256,
            backend_id=backend_id,
            profile_name=profile_name,
            model_id=mid,
        )
        p = review_path(k, reviews_dir)
        if p.is_file():
            try:
                rec = json.loads(p.read_text(encoding="utf-8"))
                rec.setdefault("model_id", mid)
                out.append(rec)
                continue
            except Exception:
                pass
        if source_fallback_index is not None:
            fb = source_fallback_index.get((source_sha256, mid))
            if fb is not None:
                out.append(fb)
    return out


def build_source_review_index(reviews_dir: Path = REVIEWS_DIR) -> dict[tuple[str, str], dict[str, Any]]:
    """Index cached non-unsafe reviews by (source_sha256, model_id) so alternate compilers sharing
    identical source files reuse source-level Astra+Neon audits cleanly."""
    idx: dict[tuple[str, str], dict[str, Any]] = {}
    if not reviews_dir.is_dir():
        return idx
    for p in sorted(reviews_dir.glob("*.json")):
        try:
            rec = json.loads(p.read_text(encoding="utf-8"))
        except Exception:
            continue
        if rec.get("profile") == "unsafe":
            continue
        ssha = rec.get("source_sha256")
        mid = rec.get("model_id")
        if isinstance(ssha, str) and isinstance(mid, str):
            idx.setdefault((ssha, mid), rec)
    return idx
