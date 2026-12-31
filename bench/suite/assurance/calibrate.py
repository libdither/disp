#!/usr/bin/env python
"""Calibration harness for multi-model AI correctness reviews (Astra + Neon).

Evaluates blind AI review predictions against the labeled seeded-bug calibration set
(bench/suite/assurance/calibration_set/), computes out-of-fold Brier score, ECE,
ROC-AUC, per-category TPR/FPR, and inter-rater agreement, and fits Platt logistic
calibration maps saved to bench/suite/assurance/calibration.json.
"""

from __future__ import annotations

import argparse
import json
import math
from pathlib import Path
import sys
from typing import Any

ASSURANCE_DIR = Path(__file__).resolve().parent
if str(ASSURANCE_DIR) not in sys.path:
    sys.path.insert(0, str(ASSURANCE_DIR))

import review as ai_review  # type: ignore[import-not-found]

CAL_SET_DIR = ASSURANCE_DIR / "calibration_set"
CAL_MANIFEST = CAL_SET_DIR / "manifest.json"
CAL_OUT = ASSURANCE_DIR / "calibration.json"


def brier_score(probs: list[float], labels: list[int]) -> float:
    if not probs:
        return 0.0
    return sum((p - y) ** 2 for p, y in zip(probs, labels)) / len(probs)


def expected_calibration_error(probs: list[float], labels: list[int], n_bins: int = 5) -> float:
    if not probs:
        return 0.0
    total = len(probs)
    ece = 0.0
    for b in range(n_bins):
        lo = b / n_bins
        hi = (b + 1) / n_bins
        bucket = [(p, y) for p, y in zip(probs, labels) if (lo <= p < hi or (b == n_bins - 1 and p == hi))]
        if not bucket:
            continue
        avg_p = sum(p for p, _ in bucket) / len(bucket)
        avg_y = sum(y for _, y in bucket) / len(bucket)
        ece += (len(bucket) / total) * abs(avg_p - avg_y)
    return ece


def roc_auc(probs: list[float], labels: list[int]) -> float | None:
    pos = [p for p, y in zip(probs, labels) if y == 1]
    neg = [p for p, y in zip(probs, labels) if y == 0]
    if not pos or not neg:
        return None
    wins = 0.0
    for pp in pos:
        for np_ in neg:
            if pp > np_:
                wins += 1.0
            elif pp == np_:
                wins += 0.5
    return wins / (len(pos) * len(neg))


def fit_platt_scaling(probs: list[float], labels: list[int], *, l2: float = 0.25, steps: int = 400) -> dict[str, float]:
    """Fit regularized logistic calibration sigmoid(a * logit(p) + b) via Newton/gradient ascent."""
    if len(probs) < 4 or len(set(labels)) < 2:
        return {"a": 1.0, "b": 0.0}
    xs = [ai_review._logit(p) for p in probs]
    a, b = 1.0, 0.0
    n = float(len(xs))
    lr = 0.08
    for _ in range(steps):
        ga = 0.0
        gb = 0.0
        for x, y in zip(xs, labels):
            pred = ai_review._sigmoid(a * x + b)
            diff = pred - y
            ga += diff * x
            gb += diff
        # L2 regularization pulls a toward 1.0 and b toward 0.0 to prevent overfitting on 50 cases.
        ga = ga / n + l2 * (a - 1.0)
        gb = gb / n + l2 * b
        a = max(0.15, min(3.5, a - lr * ga))
        b = max(-3.0, min(3.0, b - lr * gb))
    return {"a": round(a, 4), "b": round(b, 4)}


def oof_platt_predictions(probs: list[float], labels: list[int], folds: int = 5) -> list[float]:
    """Compute stratified out-of-fold Platt-calibrated probabilities."""
    n = len(probs)
    if n < folds * 2:
        return list(probs)
    out = list(probs)
    pos_idx = [i for i, y in enumerate(labels) if y == 1]
    neg_idx = [i for i, y in enumerate(labels) if y == 0]
    fold_bins: list[list[int]] = [[] for _ in range(folds)]
    for k, i in enumerate(pos_idx):
        fold_bins[k % folds].append(i)
    for k, i in enumerate(neg_idx):
        fold_bins[k % folds].append(i)

    for f in range(folds):
        val_set = set(fold_bins[f])
        tr_p = [probs[i] for i in range(n) if i not in val_set]
        tr_y = [labels[i] for i in range(n) if i not in val_set]
        platt = fit_platt_scaling(tr_p, tr_y)
        for i in val_set:
            out[i] = ai_review.apply_platt_calibration(probs[i], platt)
    return out


def evaluate_predictions(
    cases: list[dict[str, Any]],
    preds_by_model: dict[str, dict[str, dict[str, Any]]],
) -> dict[str, Any]:
    """Evaluate per-model and combined panel calibration metrics on the labeled benchmark."""
    per_model: dict[str, Any] = {}
    cal_prob_by_model: dict[str, dict[str, float]] = {}

    for model_id, cmap in sorted(preds_by_model.items()):
        ordered = [c for c in cases if c["id"] in cmap]
        raw_p = [max(1e-4, min(1.0 - 1e-4, float(cmap[c["id"]]["p_defect"]))) for c in ordered]
        labels = [1 if c["has_bug"] else 0 for c in ordered]
        platt = fit_platt_scaling(raw_p, labels)
        oof_p = oof_platt_predictions(raw_p, labels)
        cal_prob_by_model[model_id] = {c["id"]: p for c, p in zip(ordered, oof_p)}

        by_cat: dict[str, dict[str, Any]] = {}
        for cat in sorted({c["category"] for c in ordered}):
            cat_rows = [(p, y) for c, p, y in zip(ordered, oof_p, labels) if c["category"] == cat]
            pos = [p for p, y in cat_rows if y == 1]
            neg = [p for p, y in cat_rows if y == 0]
            by_cat[cat] = {
                "n": len(cat_rows),
                "tpr_at_0_5": round(sum(1 for p in pos if p >= 0.5) / len(pos), 3) if pos else None,
                "fpr_at_0_5": round(sum(1 for p in neg if p >= 0.5) / len(neg), 3) if neg else None,
            }

        per_model[model_id] = {
            "n_cases": len(ordered),
            "raw_brier": round(brier_score(raw_p, labels), 4),
            "oof_brier": round(brier_score(oof_p, labels), 4),
            "raw_ece": round(expected_calibration_error(raw_p, labels), 4),
            "oof_ece": round(expected_calibration_error(oof_p, labels), 4),
            "roc_auc": round(roc_auc(oof_p, labels) or 0.0, 4),
            "accuracy_at_0_5": round(sum(1 for p, y in zip(oof_p, labels) if (p >= 0.5) == bool(y)) / max(1, len(labels)), 4),
            "platt": platt,
            "by_category": by_cat,
        }

    # Evaluate combined multi-model panel on cases scored by >=2 models
    model_ids = sorted(preds_by_model.keys())
    shared_cases = [c for c in cases if all(c["id"] in cal_prob_by_model.get(m, {}) for m in model_ids)]
    panel_summary: dict[str, Any] = {"models": model_ids, "n_shared": len(shared_cases)}
    if shared_cases and len(model_ids) >= 2:
        p_raw_combo: list[float] = []
        y_shared: list[int] = []
        diffs: list[float] = []
        bin_agree = 0
        for c in shared_cases:
            ps = [cal_prob_by_model[m][c["id"]] for m in model_ids]
            mean_logit = sum(ai_review._logit(p) for p in ps) / len(ps)
            p_raw_combo.append(ai_review._sigmoid(mean_logit))
            y_shared.append(1 if c["has_bug"] else 0)
            diffs.append(max(ps) - min(ps))
            if len({p >= 0.5 for p in ps}) == 1:
                bin_agree += 1
        panel_platt = fit_platt_scaling(p_raw_combo, y_shared)
        panel_oof = oof_platt_predictions(p_raw_combo, y_shared)
        panel_summary.update(
            {
                "brier": round(brier_score(panel_oof, y_shared), 4),
                "ece": round(expected_calibration_error(panel_oof, y_shared), 4),
                "roc_auc": round(roc_auc(panel_oof, y_shared) or 0.0, 4),
                "accuracy_at_0_5": round(sum(1 for p, y in zip(panel_oof, y_shared) if (p >= 0.5) == bool(y)) / len(y_shared), 4),
                "mean_abs_disagreement": round(sum(diffs) / len(diffs), 4),
                "binary_agreement_rate": round(bin_agree / len(shared_cases), 4),
                "platt": panel_platt,
            }
        )

    return {
        "schema_version": 1,
        "prompt_version": ai_review.PROMPT_VERSION,
        "n_calibration_cases": len(cases),
        "per_model": per_model,
        "panel": panel_summary,
    }


def export_blind_prompts(manifest_path: Path, out_dir: Path) -> int:
    """Export blind per-case prompts (no labels, no bug hints) for Astra and Neon."""
    data = json.loads(manifest_path.read_text(encoding="utf-8"))
    out_dir.mkdir(parents=True, exist_ok=True)
    cases = data["cases"]
    bundle: list[dict[str, Any]] = []
    for c in cases:
        src_p = manifest_path.parent / c["source_file"]
        src_text = src_p.read_text(encoding="utf-8")
        prompt = ai_review.build_review_prompt(
            case_id=c["id"],
            lang_id=c["lang"],
            backend_id=c["backend"],
            profile_name=c["profile"],
            track=c["track"],
            spec_text=c["spec"],
            oracle_text=c["oracle"],
            source_text=src_text,
            compiler_flags=c.get("flags", []),
            blind=True,
        )
        bundle.append(
            {
                "case_id": c["id"],
                "lang": c["lang"],
                "backend": c["backend"],
                "profile": c["profile"],
                "max_line": len(src_text.splitlines()),
                "prompt": prompt,
            }
        )
    (out_dir / "blind_cases.json").write_text(json.dumps(bundle, indent=2) + "\n", encoding="utf-8")
    return len(bundle)


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description="Calibration benchmark runner for AI code correctness audits.")
    sub = ap.add_subparsers(dest="cmd", required=True)

    p_exp = sub.add_parser("export-blind", help="Export blind prompts (stripped of labels) for Astra/Neon")
    p_exp.add_argument("--manifest", type=Path, default=CAL_MANIFEST)
    p_exp.add_argument("--out-dir", type=Path, required=True)

    p_fit = sub.add_parser("fit", help="Evaluate model prediction JSON files and fit calibration.json")
    p_fit.add_argument("--manifest", type=Path, default=CAL_MANIFEST)
    p_fit.add_argument("--preds", action="append", required=True, help="MODEL_ID=path/to/preds.json")
    p_fit.add_argument("--out", type=Path, default=CAL_OUT)

    args = ap.parse_args(argv)
    if args.cmd == "export-blind":
        n = export_blind_prompts(args.manifest, args.out_dir)
        print(f"exported {n} blind calibration prompts to {args.out_dir / 'blind_cases.json'}")
        return 0

    data = json.loads(args.manifest.read_text(encoding="utf-8"))
    cases = data["cases"]
    max_lines = {
        c["id"]: len((args.manifest.parent / c["source_file"]).read_text(encoding="utf-8").splitlines())
        for c in cases
    }
    preds_by_model: dict[str, dict[str, dict[str, Any]]] = {}
    for spec in args.preds:
        mid, p_str = spec.split("=", 1)
        raw = json.loads(Path(p_str).read_text(encoding="utf-8"))
        items = raw if isinstance(raw, list) else raw.get("reviews", [])
        cmap: dict[str, dict[str, Any]] = {}
        for item in items:
            cid = str(item["case_id"])
            errs = ai_review.validate_review_payload(item, max_lines.get(cid, 0))
            if errs:
                raise SystemExit(f"invalid review for {mid} {cid}: {errs}")
            cmap[cid] = item
        preds_by_model[mid] = cmap

    rep = evaluate_predictions(cases, preds_by_model)
    args.out.parent.mkdir(parents=True, exist_ok=True)
    args.out.write_text(json.dumps(rep, indent=2) + "\n", encoding="utf-8")
    print(json.dumps(rep, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
