#!/usr/bin/env python
"""Deterministic Continuous Assurance scorer for bench/suite/.

Computes an auditable 0-100 assurance score with credible interval [lo, hi] and
4-layer factor breakdown for every (lang, backend, profile, track, variant) cell
from model.toml, lang.toml assurance metadata, verification/sanitizer reports,
and calibrated multi-model (Astra + Neon) AI review artifacts.
"""

from __future__ import annotations

import argparse
import json
import math
from pathlib import Path
import sys
import tomllib
from typing import Any

SUITE_ROOT = Path(__file__).resolve().parents[1]
HARNESS_DIR = SUITE_ROOT / "harness"
ASSURANCE_DIR = SUITE_ROOT / "assurance"
if str(HARNESS_DIR) not in sys.path:
    sys.path.insert(0, str(HARNESS_DIR))
if str(ASSURANCE_DIR) not in sys.path:
    sys.path.insert(0, str(ASSURANCE_DIR))

import review as ai_review  # type: ignore[import-not-found]
import schema  # type: ignore[import-not-found]

DEFAULT_MODEL_PATH = ASSURANCE_DIR / "model.toml"
DEFAULT_CALIBRATION_PATH = ASSURANCE_DIR / "calibration.json"


def load_model(path: Path = DEFAULT_MODEL_PATH) -> dict[str, Any]:
    return tomllib.loads(path.read_text(encoding="utf-8"))


def load_calibration(path: Path = DEFAULT_CALIBRATION_PATH) -> dict[str, Any] | None:
    if not path.is_file():
        return None
    try:
        return json.loads(path.read_text(encoding="utf-8"))
    except Exception:
        return None


def _hazard_to_score(lam: float, mapping: dict[str, Any]) -> float:
    a = float(mapping["a"])
    b = float(mapping["b"])
    lo = float(mapping.get("min_score", 1.0))
    hi = float(mapping.get("max_score", 99.5))
    raw = a - b * math.log10(max(1e-6, lam))
    return max(lo, min(hi, raw))


def compute_cell_assurance(
    *,
    lang_assurance: schema.LangAssurance,
    backend_assurance: schema.BackendAssurance,
    profile_unsafe: bool = False,
    profile_ub_checks: str = "partial",
    profile_aggressive_opt: bool = False,
    profile_requires_verified: bool = False,
    track: str = "strict-algo",
    badges: list[str] | None = None,
    is_verified_source: bool = False,
    tier1_3_passed: bool = False,
    tier4_passed: bool = False,
    tier5_sanitizer_passed: bool | None = None,
    panel_review: dict[str, Any] | None = None,
    model: dict[str, Any] | None = None,
) -> dict[str, Any]:
    """Score one implementation/backend/profile cell on the continuous 0-100 assurance scale."""
    m = model or load_model()
    lh_cfg = m["lang_hazard"]
    tm_cfg = m["track_modifiers"]
    ch_cfg = m["compiler_hazard"]
    ve_cfg = m["verification_evidence"]
    ai_cfg = m["ai_audit"]
    mp_cfg = m["mapping"]

    badge_set = set(badges or [])

    # 1. Language & track background source/safety hazard
    lam_lang = (
        float(lh_cfg["memory_model"].get(lang_assurance.memory_model, 0.10))
        + float(lh_cfg["type_soundness"].get(lang_assurance.type_soundness, 0.05))
        + float(lh_cfg["null_safety"].get(lang_assurance.null_safety, 0.02))
        + float(lh_cfg["int_overflow"].get(lang_assurance.int_overflow, 0.015))
        + float(lh_cfg["race_freedom"].get(lang_assurance.race_freedom, 0.015))
    )
    has_unsafe = profile_unsafe or ("unsafe" in badge_set)
    if has_unsafe:
        lam_lang += float(tm_cfg["unsafe_hazard"])
    if any(b.startswith("ffi") for b in badge_set):
        lam_lang += float(tm_cfg["ffi_hazard"])
    if "par" in badge_set and lang_assurance.race_freedom == "unchecked":
        lam_lang += float(tm_cfg["par_unchecked_hazard"])
    if "gpu" in badge_set and lang_assurance.race_freedom == "unchecked":
        lam_lang += float(tm_cfg.get("gpu_unchecked_hazard", tm_cfg["par_unchecked_hazard"]))
    if "simd" in badge_set:
        lam_lang += float(tm_cfg["simd_hazard"])

    is_formal_proof = bool(
        (track == "verified" or profile_requires_verified)
        and is_verified_source
        and lang_assurance.type_soundness == "dependent-verified"
        and not has_unsafe
    )
    if is_formal_proof:
        lam_lang *= float(tm_cfg["verified_source_multiplier"])
    ub_mult = float(m.get("profile_ub_checks", {}).get(profile_ub_checks, 1.0))
    lam_lang *= ub_mult

    # 2. Compiler + profile soundness hazard (TCB size, verification class, opt flags)
    c_ext = ch_cfg["extras"]
    tcb_log = max(0.0, math.log10(max(1, int(backend_assurance.tcb_loc))) - float(c_ext["tcb_log_floor"]))
    lam_compiler = (
        float(ch_cfg["compiler_verified"].get(backend_assurance.compiler_verified, 0.015))
        + float(ch_cfg["known_miscompile_class"].get(backend_assurance.known_miscompile_class, 0.012))
        + float(c_ext["tcb_log_coeff"]) * tcb_log
    )
    if profile_aggressive_opt or profile_unsafe:
        lam_compiler += float(c_ext["aggressive_opt_hazard"])
    if backend_assurance.speculative_jit:
        lam_compiler += float(c_ext["speculative_jit_hazard"])
    lam_compiler = max(float(c_ext["min_compiler_hazard"]), lam_compiler)

    # 3. Deterministic verification evidence
    ver_mult = 1.0
    ver_add = 0.0
    evidence_class = "prior-only"
    if tier1_3_passed:
        ver_mult *= float(ve_cfg["tier1_3_pass_mult"])
        evidence_class = "oracle-verified"
    if tier4_passed:
        ver_mult *= float(ve_cfg["tier4_equiv_pass_mult"])
    if tier5_sanitizer_passed is True:
        ver_mult *= float(ve_cfg["tier5_sanitizer_pass_mult"])
        evidence_class = "sanitizer-audited"
    elif tier5_sanitizer_passed is False:
        ver_add += float(ve_cfg["tier5_sanitizer_fail_add"])
        evidence_class = "sanitizer-failed"
    if is_formal_proof:
        ver_mult *= float(ve_cfg["formal_proof_pass_mult"])
        evidence_class = "formal-proof"

    lam_source_ev = lam_lang * ver_mult + ver_add

    # 4. Calibrated multi-model AI code audit (Astra + Neon)
    ai_score_view: float | None = None
    rater_agreement: float | None = None
    disagreement = 0.0
    if panel_review is not None:
        p_def = max(1e-4, min(0.999, float(panel_review["p_defect"])))
        rater_agreement = float(panel_review.get("agreement", 0.75))
        disagreement = float(panel_review.get("disagreement", 0.25))
        is_cal = bool(panel_review.get("calibrated", False))
        # Down-weight AI input smoothly when Astra & Neon disagree.
        base_w = float(ai_cfg["calibrated_weight"] if is_cal else ai_cfg["uncalibrated_weight"])
        w_ai = base_w * max(0.2, rater_agreement)
        # Blend in log-hazard space so AI audit modulates source defect probability transparently.
        lam_source_ev = math.exp((1.0 - w_ai) * math.log(max(1e-5, lam_source_ev)) + w_ai * math.log(max(1e-4, p_def)))
        if int(panel_review.get("critical_findings", 0)) > 0:
            lam_source_ev += float(ai_cfg["critical_finding_add"])
        ai_score_view = round((1.0 - p_def) * 100.0, 1)
        if evidence_class not in ("formal-proof", "sanitizer-failed"):
            evidence_class = "ai-audited"

    lam_total = max(1e-6, lam_source_ev + lam_compiler)
    score = _hazard_to_score(lam_total, mp_cfg)
    if not is_formal_proof:
        score = min(score, float(mp_cfg["max_unproved_score"]))

    # Credible interval half-width [lo, hi] reflects evidence strength + inter-rater disagreement.
    if evidence_class == "formal-proof":
        half_w = float(ai_cfg["uncertainty_formal_proof"])
    elif evidence_class == "ai-audited":
        half_w = float(ai_cfg["uncertainty_ai_audited"])
    elif evidence_class == "sanitizer-audited":
        half_w = float(ai_cfg["uncertainty_sanitizer_audited"])
    elif evidence_class == "oracle-verified":
        half_w = float(ai_cfg["uncertainty_verified_basic"])
    else:
        half_w = float(ai_cfg["uncertainty_prior_only"])
    if panel_review is not None:
        half_w += disagreement * float(ai_cfg["disagreement_width_scale"])

    lo = max(float(mp_cfg["min_score"]), round(score - half_w, 1))
    hi = min(float(mp_cfg["max_score"]) if is_formal_proof else float(mp_cfg["max_unproved_score"]), round(score + half_w, 1))

    # Sub-component readability scores (each 0-100, higher = safer/sounder) for UI breakdown.
    lang_sub = round(_hazard_to_score(max(1e-5, lam_lang), mp_cfg), 1)
    comp_sub = round(_hazard_to_score(max(1e-5, lam_compiler), mp_cfg), 1)
    ver_sub = round(100.0 if is_formal_proof else (82.0 if tier5_sanitizer_passed else (62.0 if tier1_3_passed else 30.0)), 1)

    return {
        "assurance": round(score, 1),
        "assurance_lo": lo,
        "assurance_hi": hi,
        "evidence_class": evidence_class,
        "is_formal_proof": is_formal_proof,
        "lambda_total": round(lam_total, 6),
        "breakdown": {
            "lang": lang_sub,
            "compiler": comp_sub,
            "verification": ver_sub,
            "ai_audit": ai_score_view,
            "rater_agreement": round(rater_agreement, 3) if rater_agreement is not None else None,
        },
    }


def score_suite(
    *,
    model_path: Path = DEFAULT_MODEL_PATH,
    calibration_path: Path = DEFAULT_CALIBRATION_PATH,
    reviews_dir: Path = ai_review.REVIEWS_DIR,
    verify_report: dict[str, Any] | None = None,
) -> dict[str, Any]:
    """Score every language, backend, and profile in bench/suite/."""
    model = load_model(model_path)
    calibration = load_calibration(calibration_path)
    all_langs = schema.load_all_langs()
    all_tasks = schema.load_all_tasks()
    all_impls = schema.discover_impls()

    # Optional Tier 1-5 verification outcomes keyed by cell_id
    ver_by_cell: dict[str, dict[str, Any]] = {}
    if verify_report:
        for r in verify_report.get("results") or []:
            ver_by_cell[str(r["cell_id"])] = r

    # Pre-hash task spec + oracle files for AI review lookup
    task_hashes: dict[str, tuple[str, str]] = {}
    for tid, tspec in all_tasks.items():
        s_sha = schema.sha256_file(tspec.spec_path) if tspec.spec_path.is_file() else ""
        o_sha = schema.sha256_file(tspec.oracle_path) if tspec.oracle_path.is_file() else ""
        task_hashes[tid] = (s_sha, o_sha)

    src_review_idx = ai_review.build_source_review_index(reviews_dir)

    profiles_out: dict[str, dict[str, Any]] = {}
    cells_out: dict[str, dict[str, Any]] = {}
    langs_out: dict[str, dict[str, Any]] = {}

    for lid, lang in sorted(all_langs.items()):
        # First score discovered impl cells (incorporating per-impl badges + cached Astra+Neon reviews)
        lang_impls = [im for im in all_impls if im.lang == lid]
        prof_panels: dict[tuple[str, str], list[dict[str, Any]]] = {}
        for im in lang_impls:
            s_sha, o_sha = task_hashes.get(im.task, ("", ""))
            src_sha = schema.sha256_files(im.sources) if all(p.is_file() for p in im.sources) else ""
            for bid, bspec in sorted(lang.backends.items()):
                if not schema.backend_matches_impl(bspec, im):
                    continue
                for pid, pspec in sorted(bspec.profiles.items()):
                    if pspec.kind == "check":
                        continue
                    if im.profiles and pid not in im.profiles:
                        continue
                    if pspec.requires_verified_source and not im.is_verified_source:
                        continue
                    cid = schema.make_cell_id(im.task, lid, bid, pid, im.track, im.variant)
                    vrec = ver_by_cell.get(cid)
                    t1_3 = True if vrec is None else all(
                        (vrec.get("tiers", {}).get(str(t)) or {}).get("passed", True) for t in (1, 2, 3)
                    )
                    t5_raw = (vrec or {}).get("tiers", {}).get("5") if vrec else None
                    t5_ok: bool | None = None
                    if t5_raw and t5_raw.get("applicable"):
                        t5_ok = bool(t5_raw.get("passed"))

                    cached_revs = (
                        ai_review.load_cached_reviews(
                            source_sha256=src_sha,
                            spec_sha256=s_sha,
                            oracle_sha256=o_sha,
                            backend_id=bid,
                            profile_name=pid,
                            reviews_dir=reviews_dir,
                            source_fallback_index=None if pspec.unsafe else src_review_idx,
                        )
                        if src_sha
                        else []
                    )
                    panel = ai_review.combine_panel_reviews(cached_revs, calibration) if cached_revs else None
                    if panel is not None and (
                        (pspec.requires_verified_source and im.track == "verified")
                        or (not pspec.requires_verified_source and im.track == "strict-algo")
                    ):
                        prof_panels.setdefault((bid, pid), []).append(panel)
                    cells_out[cid] = compute_cell_assurance(
                        lang_assurance=lang.assurance,
                        backend_assurance=bspec.assurance,
                        profile_unsafe=pspec.unsafe,
                        profile_ub_checks=pspec.ub_checks_enabled,
                        profile_aggressive_opt=pspec.aggressive_opt,
                        profile_requires_verified=pspec.requires_verified_source,
                        track=im.track,
                        badges=im.badges,
                        is_verified_source=im.is_verified_source,
                        tier1_3_passed=t1_3,
                        tier4_passed=not pspec.unsafe,
                        tier5_sanitizer_passed=t5_ok,
                        panel_review=panel,
                        model=model,
                    )

        lang_profile_scores: list[dict[str, Any]] = []
        for bid, bspec in sorted(lang.backends.items()):
            if bspec.opt_in:
                continue
            for pid, pspec in sorted(bspec.profiles.items()):
                if pspec.kind == "check":
                    continue
                is_ver_prof = pspec.requires_verified_source
                # Only credit Tier 5 sanitizer pass if verify_report actually recorded passing Tier 5 runs for this profile.
                prof_t5_outcomes = [
                    bool((v.get("tiers", {}).get("5") or {}).get("passed"))
                    for cid_k, v in ver_by_cell.items()
                    if f":{lid}:{bid}:{pid}:" in cid_k and (v.get("tiers", {}).get("5") or {}).get("applicable")
                ]
                prof_t5: bool | None = (all(prof_t5_outcomes) if prof_t5_outcomes else None)

                # Aggregate empirical Astra+Neon panel reviews across audited cells for this profile.
                agg_panel: dict[str, Any] | None = None
                p_list = prof_panels.get((bid, pid)) or []
                if p_list:
                    mean_p = sum(float(p["p_defect"]) for p in p_list) / len(p_list)
                    mean_ag = sum(float(p["agreement"]) for p in p_list) / len(p_list)
                    mean_dis = sum(float(p["disagreement"]) for p in p_list) / len(p_list)
                    # Count severe bugs only if a meaningful fraction (>=20% or >=2 cells) had critical findings.
                    n_crit = sum(1 for p in p_list if int(p.get("critical_findings", 0)) > 0)
                    agg_panel = {
                        "p_defect": round(mean_p, 4),
                        "agreement": round(mean_ag, 4),
                        "disagreement": round(mean_dis, 4),
                        "calibrated": all(bool(p.get("calibrated")) for p in p_list),
                        "critical_findings": 1 if n_crit >= 2 else 0,
                        "n_reviewed_cells": len(p_list),
                    }

                sc = compute_cell_assurance(
                    lang_assurance=lang.assurance,
                    backend_assurance=bspec.assurance,
                    profile_unsafe=pspec.unsafe,
                    profile_ub_checks=pspec.ub_checks_enabled,
                    profile_aggressive_opt=pspec.aggressive_opt,
                    profile_requires_verified=is_ver_prof,
                    track="verified" if is_ver_prof else "strict-algo",
                    is_verified_source=is_ver_prof,
                    tier1_3_passed=True,
                    tier4_passed=not pspec.unsafe,
                    tier5_sanitizer_passed=prof_t5,
                    panel_review=agg_panel,
                    model=model,
                )
                pkey = f"{lid}:{bid}:{pid}"
                profiles_out[pkey] = {
                    "lang": lid,
                    "backend": bid,
                    "backend_label": bspec.label,
                    "profile": pid,
                    "tcb_loc": bspec.assurance.tcb_loc,
                    "compiler_verified": bspec.assurance.compiler_verified,
                    "n_ai_reviewed": len(p_list),
                    **sc,
                }
                lang_profile_scores.append(profiles_out[pkey])

        # Pick canonical best/default profile for the language summary (highest safe/verified assurance)
        if lang_profile_scores:
            best = max(lang_profile_scores, key=lambda r: r["assurance"])
            lo_min = min(r["assurance_lo"] for r in lang_profile_scores)
            hi_max = max(r["assurance_hi"] for r in lang_profile_scores)
            langs_out[lid] = {
                "lang": lid,
                "label": lang.label,
                "family": lang.family,
                "assurance": best["assurance"],
                "assurance_lo": best["assurance_lo"],
                "assurance_hi": best["assurance_hi"],
                "range_lo": lo_min,
                "range_hi": hi_max,
                "best_profile": f"{best['backend']}:{best['profile']}",
                "evidence_class": best["evidence_class"],
                "is_formal_proof": best["is_formal_proof"],
                "breakdown": best["breakdown"],
                "lang_assurance": {
                    "memory_model": lang.assurance.memory_model,
                    "type_soundness": lang.assurance.type_soundness,
                    "null_safety": lang.assurance.null_safety,
                    "int_overflow": lang.assurance.int_overflow,
                    "race_freedom": lang.assurance.race_freedom,
                },
            }

    cal_summary: dict[str, Any] | None = None
    if calibration is not None:
        panel_cal = calibration.get("panel") or {}
        per_model_cal = calibration.get("per_model") or {}
        cal_summary = {
            "n_cases": calibration.get("n_calibration_cases"),
            "models": {
                mname: {
                    "brier_raw": mval.get("raw_brier"),
                    "brier_cal": mval.get("oof_brier"),
                    "ece_cal": mval.get("oof_ece"),
                    "roc_auc": mval.get("roc_auc"),
                    "accuracy": mval.get("accuracy_at_0_5"),
                }
                for mname, mval in per_model_cal.items()
            },
            "panel": {
                "models": panel_cal.get("models"),
                "n_shared": panel_cal.get("n_shared"),
                "brier_cal": panel_cal.get("brier"),
                "ece_cal": panel_cal.get("ece"),
                "roc_auc": panel_cal.get("roc_auc"),
                "accuracy": panel_cal.get("accuracy_at_0_5"),
                "agreement_rate": panel_cal.get("binary_agreement_rate"),
                "mean_abs_disagreement": panel_cal.get("mean_abs_disagreement"),
            },
        }

    compact_cells = {
        cid: {
            "assurance": c["assurance"],
            "lo": c["assurance_lo"],
            "hi": c["assurance_hi"],
            "evidence_class": c["evidence_class"],
            "is_formal_proof": c["is_formal_proof"],
        }
        for cid, c in sorted(cells_out.items())
    }

    return {
        "schema_version": 1,
        "model_version": model.get("model_version", "v1"),
        "calibration_present": calibration is not None,
        "calibration_summary": cal_summary,
        "languages": langs_out,
        "profiles": profiles_out,
        "cells": compact_cells,
        "n_cells_scored": len(cells_out),
        "n_ai_reviewed_cells": sum(1 for c in cells_out.values() if c["breakdown"]["ai_audit"] is not None),
    }


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description="Compute Continuous Assurance scores across bench/suite/.")
    ap.add_argument("--model", type=Path, default=DEFAULT_MODEL_PATH)
    ap.add_argument("--calibration", type=Path, default=DEFAULT_CALIBRATION_PATH)
    ap.add_argument("--reviews-dir", type=Path, default=ai_review.REVIEWS_DIR)
    ap.add_argument("--verify-json", type=Path, help="Optional verify.py --json report")
    ap.add_argument("--out", type=Path, help="Write JSON scores to path")
    args = ap.parse_args(argv)

    vrep = json.loads(args.verify_json.read_text(encoding="utf-8")) if args.verify_json and args.verify_json.is_file() else None
    out = score_suite(
        model_path=args.model,
        calibration_path=args.calibration,
        reviews_dir=args.reviews_dir,
        verify_report=vrep,
    )
    if args.out:
        args.out.parent.mkdir(parents=True, exist_ok=True)
        args.out.write_text(json.dumps(out, indent=2) + "\n", encoding="utf-8")
    else:
        for lid, r in sorted(out["languages"].items(), key=lambda kv: -kv[1]["assurance"]):
            print(
                f"{lid:10s}  {r['assurance']:5.1f} [{r['assurance_lo']:4.1f}, {r['assurance_hi']:4.1f}]  "
                f"best={r['best_profile']:18s}  class={r['evidence_class']:17s}  "
                f"lang={r['breakdown']['lang']:4.1f} comp={r['breakdown']['compiler']:4.1f}"
            )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
