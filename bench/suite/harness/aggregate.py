#!/usr/bin/env python
"""Multi-machine benchmark ledger, cross-machine dynamics analyzer, and standalone HTML report."""

from __future__ import annotations

import argparse
from collections import defaultdict
from datetime import datetime, timezone
import html
import json
import math
from pathlib import Path
import re
import shutil
import subprocess
import sys
from typing import Any

if __package__ in (None, ""):
    _HARNESS_DIR = Path(__file__).resolve().parent
    if str(_HARNESS_DIR) not in sys.path:
        sys.path.insert(0, str(_HARNESS_DIR))
    import schema  # type: ignore[import-not-found]
    import stats  # type: ignore[import-not-found]
else:
    from . import schema, stats

CLBG_KEYS = {
    "fannkuchredux",
    "pidigits",
    "mandelbrot",
    "spectralnorm",
    "nbody",
    "fasta",
    "binarytrees",
    "revcomp",
    "knucleotide",
    "regexredux",
}

PALETTE = [
    "#60a5fa",
    "#34d399",
    "#f472b6",
    "#fbbf24",
    "#a78bfa",
    "#fb7185",
    "#2dd4bf",
    "#f97316",
    "#38bdf8",
    "#c084fc",
    "#a3e635",
    "#e879f9",
]

PROFILE_ORDER = ["dev", "opt", "max", "verified", "unsafe"]

HEX64_RE = re.compile(r"^[a-f0-9]{64}$")
HEX40_RE = re.compile(r"^[a-f0-9]{40}$")
STDIN_REQUIRED_TASKS = ("revcomp", "knucleotide", "regexredux")

CANONICAL_NATIVE_TASKS: tuple[dict[str, Any], ...] = (
    {
        "key": "helloworld",
        "name": "helloworld",
        "category": "startup",
        "isClbg": False,
        "defaultSourceFile": "lib/bench/helloworld.disp",
        "defaultParams": "fresh process",
        "defaultCliArg": "",
    },
    {
        "key": "fannkuchredux",
        "name": "fannkuch-redux",
        "category": "numeric",
        "isClbg": True,
        "defaultSourceFile": "bench/clbg/fannkuchredux.disp",
        "defaultParams": "N={arg}",
        "defaultCliArg": "9",
    },
    {
        "key": "pidigits",
        "name": "pidigits",
        "category": "numeric",
        "isClbg": True,
        "defaultSourceFile": "bench/clbg/pidigits.disp",
        "defaultParams": "{arg} digits",
        "defaultCliArg": "150",
    },
    {
        "key": "mandelbrot",
        "name": "mandelbrot",
        "category": "numeric",
        "isClbg": True,
        "defaultSourceFile": "bench/clbg/mandelbrot.disp",
        "defaultParams": "{arg}×{arg} PBM",
        "defaultCliArg": "400",
    },
    {
        "key": "spectralnorm",
        "name": "spectral-norm",
        "category": "numeric",
        "isClbg": True,
        "defaultSourceFile": "bench/clbg/spectralnorm.disp",
        "defaultParams": "N={arg}",
        "defaultCliArg": "200",
    },
    {
        "key": "nbody",
        "name": "n-body",
        "category": "numeric",
        "isClbg": True,
        "defaultSourceFile": "bench/clbg/nbody.disp",
        "defaultParams": "{arg} steps",
        "defaultCliArg": "5000",
    },
    {
        "key": "fasta",
        "name": "fasta",
        "category": "text-io",
        "isClbg": True,
        "defaultSourceFile": "bench/clbg/fasta.disp",
        "defaultParams": "N={arg}",
        "defaultCliArg": "50000",
    },
    {
        "key": "binarytrees",
        "name": "binary-trees",
        "category": "allocation",
        "isClbg": True,
        "defaultSourceFile": "bench/clbg/binarytrees.disp",
        "defaultParams": "depth={arg}",
        "defaultCliArg": "12",
    },
    {
        "key": "revcomp",
        "name": "reverse-complement",
        "category": "text-io",
        "isClbg": True,
        "defaultSourceFile": "bench/clbg/revcomp.disp",
        "defaultParams": "FASTA N={stdin_arg}",
        "defaultCliArg": "",
    },
    {
        "key": "knucleotide",
        "name": "k-nucleotide",
        "category": "text-io",
        "isClbg": True,
        "defaultSourceFile": "bench/clbg/knucleotide.disp",
        "defaultParams": "FASTA N={stdin_arg}",
        "defaultCliArg": "",
    },
    {
        "key": "regexredux",
        "name": "regex-redux",
        "category": "text-io",
        "isClbg": True,
        "defaultSourceFile": "bench/clbg/regexredux.disp",
        "defaultParams": "FASTA N={stdin_arg}",
        "defaultCliArg": "",
    },
)


def discover_campaigns(runs_dir: Path, out_dir: Path | None = None) -> list[Path]:
    """Recursively find campaign directories containing manifest.json and raw.jsonl(.gz)."""
    runs_dir = Path(runs_dir).resolve()
    out_resolved = Path(out_dir).resolve() if out_dir else None
    found: list[Path] = []
    if not runs_dir.exists():
        return found
    for manifest_p in sorted(runs_dir.rglob("manifest.json")):
        cdir = manifest_p.parent.resolve()
        if cdir.name == "merged" or "merged" in cdir.relative_to(runs_dir).parts:
            continue
        if out_resolved is not None and (cdir == out_resolved or out_resolved in cdir.parents):
            continue
        if schema.find_raw_jsonl(cdir) is not None:
            found.append(cdir)
    return found


def load_or_refresh_summary(
    campaign_dir: Path,
    *,
    force_recompute: bool = False,
    bootstrap_iters: int = 2000,
) -> dict[str, Any]:
    summary_p = campaign_dir / "summary.json"
    manifest_p = campaign_dir / "manifest.json"
    raw_p = schema.find_raw_jsonl(campaign_dir)
    stale = force_recompute or (not summary_p.is_file())
    if not stale:
        sm = summary_p.stat().st_mtime
        if (raw_p is not None and raw_p.stat().st_mtime > sm) or (
            manifest_p.is_file() and manifest_p.stat().st_mtime > sm
        ):
            stale = True
    if stale:
        return stats.summarize_campaign(campaign_dir, bootstrap_iters=bootstrap_iters)
    return json.loads(summary_p.read_text())


def _median_non_null(vals: list[float | None]) -> float | None:
    clean = [float(v) for v in vals if v is not None and math.isfinite(float(v))]
    return round(stats._median(clean), 6) if clean else None


def build_machine_scorecard(summaries_by_machine: dict[str, list[dict[str, Any]]]) -> list[dict[str, Any]]:
    scorecard: list[dict[str, Any]] = []
    for slug, camp_list in sorted(summaries_by_machine.items()):
        # Use latest campaign metadata for machine description.
        ordered = sorted(camp_list, key=lambda s: str(s.get("recorded_at") or s.get("campaign_id") or ""))
        latest = ordered[-1]
        m = latest.get("machine", {})

        aa_hws = [
            c.get("aa_control", {}).get("aa_half_width_pct")
            for c in ordered
            if c.get("aa_control", {}).get("aa_half_width_pct") is not None
        ]
        verdicts = [c.get("aa_control", {}).get("verdict", "NO_DATA") for c in ordered]
        # Worst observed non-NO_DATA verdict across machine campaigns (conservative health indicator).
        verdict_rank = {"NOISY": 3, "MODERATE": 2, "CLEAN": 1, "NO_DATA": 0}
        worst_verdict = max(verdicts, key=lambda v: verdict_rank.get(v, 0)) if verdicts else "NO_DATA"

        intra = _median_non_null([c.get("noise_dynamics", {}).get("median_intra_block_cv") for c in ordered])
        inter = _median_non_null([c.get("noise_dynamics", {}).get("median_inter_block_cv") for c in ordered])
        eta2 = _median_non_null([c.get("noise_dynamics", {}).get("median_env_pad_eta2") for c in ordered])
        drift = _median_non_null([c.get("noise_dynamics", {}).get("median_drift_spearman") for c in ordered])

        amb_list = [
            c["ambiguity_summary"]
            for c in ordered
            if isinstance(c.get("ambiguity_summary"), dict)
        ]
        pmu_hw_ok: bool | None = None
        pmu_reason: str | None = None
        for a in reversed(amb_list):
            if "pmu_hw_ok" in a:
                pmu_hw_ok = a.get("pmu_hw_ok")
                pmu_reason = a.get("pmu_reason")
                break
        median_preemption_rate = _median_non_null([a.get("median_preemption_rate") for a in amb_list])
        median_ghz_cv = _median_non_null([a.get("median_effective_ghz_cv") for a in amb_list])
        amb_flag_counts: dict[str, int] = defaultdict(int)
        for a in amb_list:
            for fl, cnt in (a.get("flag_counts") or {}).items():
                amb_flag_counts[fl] += int(cnt)

        scorecard.append(
            {
                "slug": slug,
                "hostname": m.get("hostname", slug),
                "arch": m.get("arch", "unknown"),
                "cpu_model": m.get("cpu_model", "unknown"),
                "env_class": m.get("env_class", "unknown"),
                "governor": m.get("governor"),
                "turbo_enabled": m.get("turbo_enabled"),
                "aa_half_width_pct": round(stats._median([float(x) for x in aa_hws]), 3) if aa_hws else None,
                "noise_verdict": worst_verdict,
                "median_intra_cv": intra,
                "median_inter_cv": inter,
                "median_env_pad_eta2": eta2,
                "median_drift_spearman": drift,
                "pmu_hw_ok": pmu_hw_ok,
                "pmu_reason": pmu_reason,
                "median_preemption_rate": median_preemption_rate,
                "median_ghz_cv": median_ghz_cv,
                "ambiguity_flag_counts": dict(sorted(amb_flag_counts.items())),
                "campaigns": len(ordered),
                "campaign_ids": [c.get("campaign_id") for c in ordered],
            }
        )
    return scorecard


def compute_rank_correlation_matrix(
    latest_cells_by_machine: dict[str, dict[tuple[str, str, str, Any], dict[str, Any]]],
) -> dict[str, Any]:
    """Pairwise Spearman rho and Kendall tau across shared runtime cells between machines."""
    slugs = sorted(latest_cells_by_machine.keys())
    matrix: dict[str, dict[str, Any]] = {}
    for m1 in slugs:
        matrix[m1] = {}
        c1 = latest_cells_by_machine[m1]
        for m2 in slugs:
            if m1 == m2:
                rt_cnt = sum(1 for k in c1 if k[1] == "runtime" and k[2] == "exec" and k[3] is None)
                matrix[m1][m2] = {"spearman_rho": 1.0, "kendall_tau": 1.0, "shared_cells": rt_cnt}
                continue
            c2 = latest_cells_by_machine[m2]
            shared = sorted(
                k
                for k in (set(c1.keys()) & set(c2.keys()))
                if k[1] == "runtime" and k[2] == "exec" and k[3] is None
            )
            if len(shared) < 2:
                shared = sorted(k for k in (set(c1.keys()) & set(c2.keys())) if k[3] is None)
            xs = [float(c1[k]["median_ms"]) for k in shared]
            ys = [float(c2[k]["median_ms"]) for k in shared]
            rho = stats.spearman_corr(xs, ys)
            tau = stats.kendall_tau_b(xs, ys)
            matrix[m1][m2] = {
                "spearman_rho": round(rho, 5) if rho is not None else None,
                "kendall_tau": round(tau, 5) if tau is not None else None,
                "shared_cells": len(shared),
            }
    return {"machines": slugs, "pairs": matrix}


def compute_invariance_analysis(
    latest_cells_by_machine: dict[str, dict[tuple[str, str, str, Any], dict[str, Any]]],
    machine_meta: dict[str, dict[str, Any]],
) -> list[dict[str, Any]]:
    """Classify cells measured on >=2 machines as machine-invariant, arch-sensitive, or noise-dominated."""
    # Group runtime exec cells across machines.
    by_cell: dict[tuple[str, str, str, Any], dict[str, dict[str, Any]]] = defaultdict(dict)
    for slug, cmap in latest_cells_by_machine.items():
        for k, cell in cmap.items():
            if k[1] == "runtime" and k[2] == "exec" and k[3] is None:
                by_cell[k][slug] = cell

    # Precompute fallback shared anchor per task (prefer c:gcc:opt, else any cell present on all machines).
    by_task_cells: dict[str, dict[str, dict[str, dict[str, Any]]]] = defaultdict(lambda: defaultdict(dict))
    for k, m_map in by_cell.items():
        cid = k[0]
        task = next(iter(m_map.values()))["task"]
        by_task_cells[task][cid] = m_map

    results: list[dict[str, Any]] = []
    for k, m_map in sorted(by_cell.items()):
        if len(m_map) < 2:
            continue
        sample = next(iter(m_map.values()))
        task = sample["task"]
        slugs = sorted(m_map.keys())

        # Determine if every machine already has a local baseline ratio vs the same baseline config.
        use_native_ratio = all(
            m_map[s].get("ratio") is not None and float(m_map[s]["ratio"]) > 0.0 for s in slugs
        )
        anchor_cid: str | None = None
        if not use_native_ratio:
            # Find shared anchor cell present on all these machines for this task.
            candidates = [
                cid
                for cid, cm in by_task_cells[task].items()
                if all(s in cm and cm[s]["median_ms"] > 0.0 for s in slugs)
            ]
            if candidates:
                candidates.sort(key=lambda cid: (0 if ":c:gcc:opt:" in cid else 1, cid))
                anchor_cid = candidates[0]

        per_machine: dict[str, dict[str, Any]] = {}
        ratios: list[float] = []
        intervals: list[tuple[float, float]] = []
        rel_hws: list[float] = []
        arches: set[str] = set()

        for s in slugs:
            c = m_map[s]
            arch = machine_meta.get(s, {}).get("arch", "unknown")
            arches.add(arch)
            if use_native_ratio:
                r = float(c["ratio"])
                ci = c.get("ratio_ci95") or [r, r]
                lo, hi = float(ci[0]), float(ci[1])
                base_ref = c.get("baseline_cell_id")
            elif anchor_cid is not None:
                anc = by_task_cells[task][anchor_cid][s]
                a_med = float(anc["median_ms"])
                r = float(c["median_ms"]) / a_med
                c_ci = c.get("ci95_ms") or [c["median_ms"], c["median_ms"]]
                a_ci = anc.get("ci95_ms") or [a_med, a_med]
                lo = float(c_ci[0]) / max(float(a_ci[1]), 1e-12)
                hi = float(c_ci[1]) / max(float(a_ci[0]), 1e-12)
                base_ref = anchor_cid
            else:
                continue

            ratios.append(r)
            intervals.append((lo, hi))
            rel_hws.append(((hi - lo) / (2.0 * r)) if r > 0 else 0.0)
            per_machine[s] = {
                "arch": arch,
                "env_class": machine_meta.get(s, {}).get("env_class", "unknown"),
                "ratio": round(r, 5),
                "ratio_ci95": [round(lo, 5), round(hi, 5)],
                "median_ms": c["median_ms"],
                "display_ms": c.get("display_ms"),
                "baseline_cell_id": base_ref,
            }

        if len(ratios) < 2:
            continue
        min_r = min(ratios)
        max_r = max(ratios)
        max_div = ((max_r - min_r) / min_r) if min_r > 0.0 else 0.0

        # Check whether any machine pair is statistically separated (non-overlapping CIs).
        any_separated = False
        for i in range(len(intervals)):
            for j in range(i + 1, len(intervals)):
                if intervals[i][1] < intervals[j][0] or intervals[j][1] < intervals[i][0]:
                    any_separated = True
                    break
            if any_separated:
                break
        all_overlap = not any_separated
        max_rel_hw = max(rel_hws) if rel_hws else 0.0

        if max_div < 0.15 and max_rel_hw < 0.15:
            classification = "machine-invariant"
        elif all_overlap:
            classification = "noise-dominated"
        else:
            classification = "arch-sensitive"

        results.append(
            {
                "cell_id": k[0],
                "task": sample["task"],
                "lang": sample["lang"],
                "backend": sample["backend"],
                "profile": sample["profile"],
                "track": sample["track"],
                "machines": slugs,
                "arches": sorted(arches),
                "differs_by_arch": len(arches) > 1,
                "max_divergence_pct": round(max_div * 100.0, 2),
                "cis_overlap": all_overlap,
                "classification": classification,
                "by_machine": per_machine,
            }
        )
    return results


def compute_breakeven_table(
    latest_cells_by_machine: dict[str, dict[tuple[str, str, str, Any], dict[str, Any]]],
) -> list[dict[str, Any]]:
    """Compute breakeven_runs = (compile_max_ms - compile_dev_ms) / (run_dev_ms - run_max_ms)."""
    rows: list[dict[str, Any]] = []
    for slug, cmap in sorted(latest_cells_by_machine.items()):
        # Group by (task, lang, backend, track) -> profile -> {compile, runtime}
        grouped: dict[tuple[str, str, str, str], dict[str, dict[str, float]]] = defaultdict(
            lambda: defaultdict(dict)
        )
        for (_, kind, phase, scale_n), c in cmap.items():
            if scale_n is not None:
                continue
            gkey = (c["task"], c["lang"], c["backend"], c["track"])
            if kind == "compile" and phase == "cold-build":
                grouped[gkey][c["profile"]]["compile_ms"] = float(c["median_ms"])
            elif kind == "runtime" and phase == "exec":
                grouped[gkey][c["profile"]]["run_ms"] = float(c["median_ms"])

        for (task, lang, backend, track), profs in sorted(grouped.items()):
            dev = profs.get("dev", {})
            mx = profs.get("max", {})
            if not (
                "compile_ms" in dev and "run_ms" in dev and "compile_ms" in mx and "run_ms" in mx
            ):
                continue
            c_dev, r_dev = dev["compile_ms"], dev["run_ms"]
            c_max, r_max = mx["compile_ms"], mx["run_ms"]
            dc = c_max - c_dev
            dr = r_dev - r_max
            if dr > 0.0:
                if dc <= 0.0:
                    be: float | None = 0.0
                    status = "free_win"
                else:
                    be = round(dc / dr, 2)
                    status = "pays_off"
            else:
                be = None
                status = "never"
            speedup_pct = round((dr / r_dev) * 100.0, 2) if r_dev > 0.0 else None
            rows.append(
                {
                    "machine": slug,
                    "task": task,
                    "lang": lang,
                    "backend": backend,
                    "track": track,
                    "compile_dev_ms": round(c_dev, 4),
                    "compile_max_ms": round(c_max, 4),
                    "run_dev_ms": round(r_dev, 4),
                    "run_max_ms": round(r_max, 4),
                    "delta_compile_ms": round(dc, 4),
                    "delta_run_ms": round(dr, 4),
                    "speedup_pct": speedup_pct,
                    "breakeven_runs": be,
                    "status": status,
                }
            )
    return rows


def aggregate_runs(
    runs_dir: Path,
    out_dir: Path,
    *,
    force_recompute: bool = False,
    bootstrap_iters: int = 2000,
    export_status_json: Path | None = None,
    export_status_native: Path | None = None,
    export_status_suite: Path | None = None,
    native_machine: str | None = None,
    native_c_profile: str = "opt",
) -> dict[str, Any]:
    """Refresh campaign summaries, compute multi-machine dynamics, and emit merged.json + report.html."""
    runs_dir = Path(runs_dir)
    out_dir = Path(out_dir)
    out_dir.mkdir(parents=True, exist_ok=True)

    campaign_dirs = discover_campaigns(runs_dir, out_dir=out_dir)
    summaries_by_machine: dict[str, list[dict[str, Any]]] = defaultdict(list)
    all_campaigns: list[dict[str, Any]] = []

    for cdir in campaign_dirs:
        s = load_or_refresh_summary(
            cdir, force_recompute=force_recompute, bootstrap_iters=bootstrap_iters
        )
        slug = s.get("machine", {}).get("slug") or cdir.parent.name
        s_copy = dict(s)
        s_copy["campaign_path"] = str(cdir)
        summaries_by_machine[slug].append(s_copy)
        all_campaigns.append(
            {
                "machine_slug": slug,
                "campaign_id": s.get("campaign_id"),
                "recorded_at": s.get("recorded_at"),
                "git_rev": s.get("git_rev"),
                "path": str(cdir),
                "n_raw_rows": s.get("n_raw_rows", 0),
                "n_cells": s.get("n_cells", 0),
                "aa_verdict": s.get("aa_control", {}).get("verdict"),
                "aa_half_width_pct": s.get("aa_control", {}).get("aa_half_width_pct"),
            }
        )

    all_campaigns.sort(key=lambda c: (str(c.get("recorded_at") or ""), str(c.get("campaign_id") or "")))
    # Latest cell measurement per (machine, cell_id, kind, phase, scale_n).
    latest_cells_by_machine: dict[str, dict[tuple[str, str, str, Any], dict[str, Any]]] = {}
    paired_comp_by_machine: dict[str, dict[tuple[str, str, str, Any], dict[str, Any]]] = {}
    machine_meta: dict[str, dict[str, Any]] = {}
    scale_fits_by_machine: dict[str, dict[str, Any]] = {}
    pareto_by_machine: dict[str, dict[str, Any]] = {}
    geomean_by_machine: dict[str, dict[str, Any]] = {}

    for slug, camp_list in sorted(summaries_by_machine.items()):
        ordered = sorted(camp_list, key=lambda s: str(s.get("recorded_at") or s.get("campaign_id") or ""))
        cmap: dict[tuple[str, str, str, Any], dict[str, Any]] = {}
        pcmap: dict[tuple[str, str, str, Any], dict[str, Any]] = {}
        scale_acc: dict[str, Any] = {}
        geomean_acc: dict[str, Any] = {}
        for camp in ordered:
            machine_meta[slug] = camp.get("machine", {"slug": slug})
            cid_camp = camp.get("campaign_id")
            rec_at = camp.get("recorded_at")
            camp_rt_by_task_cid: dict[tuple[str, str], dict[str, Any]] = {
                (c["task"], c["cell_id"]): c
                for c in camp.get("cells", [])
                if c.get("kind") == "runtime" and c.get("phase") == "exec" and c.get("scale_n") is None
            }
            camp_comp_by_task_cid: dict[tuple[str, str], dict[str, Any]] = {
                (c["task"], c["cell_id"]): c
                for c in camp.get("cells", [])
                if c.get("kind") == "compile" and c.get("phase") == "cold-build" and c.get("scale_n") is None
            }
            for cell in camp.get("cells", []):
                ck = (cell["cell_id"], cell["kind"], cell["phase"], cell.get("scale_n"))
                enriched = dict(cell)
                enriched["machine"] = slug
                enriched["arch"] = machine_meta[slug].get("arch", "unknown")
                enriched["env_class"] = machine_meta[slug].get("env_class", "unknown")
                enriched["campaign_id"] = cid_camp
                enriched["recorded_at"] = rec_at
                if (
                    cell.get("kind") == "runtime"
                    and cell.get("phase") == "exec"
                    and cell.get("scale_n") is None
                    and cell.get("verified") is not False
                    and cell.get("median_ms") is not None
                ):
                    if _is_gcc_opt_baseline_cell(cell):
                        enriched["gcc_opt_comparison"] = {
                            "baseline_cell_id": cell["cell_id"],
                            "baseline_ms": float(cell["median_ms"]),
                            "ratio": 1.0,
                            "ratio_ci95": [1.0, 1.0],
                            "pmu": cell.get("pmu_medians") or {},
                            "pmu_coverage": (cell.get("ambiguity") or {}).get("pmu_min_coverage"),
                        }
                    else:
                        expected_base_cid = f"{cell['task']}:c:gcc:opt:strict-algo"
                        if str(cell.get("baseline_cell_id") or "") == expected_base_cid:
                            base_c = camp_rt_by_task_cid.get((cell["task"], expected_base_cid))
                            r_val = cell.get("ratio")
                            if (
                                base_c is not None
                                and _is_gcc_opt_baseline_cell(base_c)
                                and base_c.get("workload") == cell.get("workload")
                                and base_c.get("median_ms") is not None
                                and r_val is not None
                                and math.isfinite(float(r_val))
                                and float(r_val) > 0.0
                            ):
                                r_ci = cell.get("ratio_ci95")
                                enriched["gcc_opt_comparison"] = {
                                    "baseline_cell_id": expected_base_cid,
                                    "baseline_ms": float(base_c["median_ms"]),
                                    "ratio": float(r_val),
                                    "ratio_ci95": [float(r_ci[0]), float(r_ci[1])]
                                    if (isinstance(r_ci, list) and len(r_ci) == 2)
                                    else None,
                                    "pmu": base_c.get("pmu_medians") or {},
                                    "pmu_coverage": (base_c.get("ambiguity") or {}).get("pmu_min_coverage"),
                                }
                if (
                    cell.get("kind") == "compile"
                    and cell.get("phase") == "cold-build"
                    and cell.get("scale_n") is None
                    and cell.get("verified") is not False
                    and cell.get("median_ms") is not None
                    and float(cell["median_ms"]) > 0.0
                ):
                    expected_base_cid = f"{cell['task']}:c:gcc:opt:strict-algo"
                    if _is_gcc_opt_baseline_cell(cell):
                        enriched["gcc_opt_compile_comparison"] = {
                            "baseline_cell_id": cell["cell_id"],
                            "baseline_ms": float(cell["median_ms"]),
                            "ratio": 1.0,
                        }
                    else:
                        base_comp = camp_comp_by_task_cid.get((cell["task"], expected_base_cid))
                        if (
                            base_comp is not None
                            and _is_gcc_opt_baseline_cell(base_comp)
                            and base_comp.get("workload") == cell.get("workload")
                            and base_comp.get("median_ms") is not None
                            and float(base_comp["median_ms"]) > 0.0
                        ):
                            enriched["gcc_opt_compile_comparison"] = {
                                "baseline_cell_id": expected_base_cid,
                                "baseline_ms": float(base_comp["median_ms"]),
                                "ratio": float(cell["median_ms"]) / float(base_comp["median_ms"]),
                            }
                prev = cmap.get(ck)
                if prev is None or WORKLOAD_RANK.get(str(enriched.get("workload") or ""), 0) >= WORKLOAD_RANK.get(
                    str(prev.get("workload") or ""), 0
                ):
                    cmap[ck] = enriched
                ccmp_val = enriched.get("gcc_opt_compile_comparison")
                if isinstance(ccmp_val, dict) and _positive_finite(ccmp_val.get("ratio")):
                    prev_p = pcmap.get(ck)
                    if prev_p is None or WORKLOAD_RANK.get(str(enriched.get("workload") or ""), 0) >= WORKLOAD_RANK.get(
                        str(prev_p.get("workload") or ""), 0
                    ):
                        pcmap[ck] = enriched
            for sk, sv in camp.get("scale_funcs_fit", {}).items():
                scale_acc[sk] = dict(sv, machine=slug, arch=machine_meta[slug].get("arch", "unknown"))
            for gk, gv in camp.get("geomean_by_config", {}).items():
                prev = geomean_acc.get(gk)
                if prev is None or int(gv.get("n_tasks", 0)) >= int(prev.get("n_tasks", 0)):
                    geomean_acc[gk] = gv
        latest_cells_by_machine[slug] = cmap
        paired_comp_by_machine[slug] = pcmap
        if scale_acc:
            scale_fits_by_machine[slug] = scale_acc
        if geomean_acc:
            geomean_by_machine[slug] = geomean_acc
        if cmap:
            pareto_by_machine[slug] = stats.compute_pareto_frontiers(list(cmap.values()))

    scorecard = build_machine_scorecard(summaries_by_machine)
    rank_matrix = compute_rank_correlation_matrix(latest_cells_by_machine)
    invariance = compute_invariance_analysis(latest_cells_by_machine, machine_meta)
    breakeven = compute_breakeven_table(latest_cells_by_machine)

    flat_cells = [
        cell
        for slug in sorted(latest_cells_by_machine.keys())
        for cell in sorted(
            latest_cells_by_machine[slug].values(),
            key=lambda c: (c["task"], c["lang"], c["backend"], c["profile"], c["phase"], str(c.get("scale_n"))),
        )
    ]

    # Only emit paired compile cells that were superseded in latest_cells_by_machine by an unpaired run.
    flat_paired_overrides = [
        cell
        for slug in sorted(paired_comp_by_machine.keys())
        for ck, cell in sorted(
            paired_comp_by_machine[slug].items(),
            key=lambda kv: (kv[1]["task"], kv[1]["lang"], kv[1]["backend"], kv[1]["profile"], kv[1]["phase"], str(kv[1].get("scale_n"))),
        )
        if latest_cells_by_machine.get(slug, {}).get(ck) is not cell
    ]

    merged: dict[str, Any] = {
        "schema_version": 1,
        "generated_at": datetime.now(timezone.utc).isoformat(),
        "n_campaigns": len(all_campaigns),
        "n_machines": len(scorecard),
        "campaigns": all_campaigns,
        "machine_scorecard": scorecard,
        "rank_correlation_matrix": rank_matrix,
        "invariance_analysis": invariance,
        "breakeven_table": breakeven,
        "geomean_by_machine": geomean_by_machine,
        "pareto_by_machine": pareto_by_machine,
        "scale_funcs_by_machine": scale_fits_by_machine,
        "paired_compile_overrides": flat_paired_overrides,
        "cells": flat_cells,
    }

    (out_dir / "merged.json").write_text(json.dumps(merged, indent=2) + "\n")
    (out_dir / "report.html").write_text(render_html_report(merged))

    if export_status_json is not None:
        bridge = build_status_bridge(merged)
        export_status_json.parent.mkdir(parents=True, exist_ok=True)
        export_status_json.write_text(json.dumps(bridge, indent=2) + "\n")

    if export_status_native is not None:
        native_run = build_status_native_run(
            runs_dir,
            machine_slug=native_machine,
            c_profile=native_c_profile,
        )
        export_status_native.parent.mkdir(parents=True, exist_ok=True)
        export_status_native.write_text(json.dumps(native_run, indent=2) + "\n")

    if export_status_suite is not None:
        suite_summary = build_status_suite_summary(merged)
        export_status_suite.parent.mkdir(parents=True, exist_ok=True)
        export_status_suite.write_text(json.dumps(suite_summary, indent=2) + "\n")

    return merged


def build_status_bridge(merged: dict[str, Any]) -> dict[str, Any]:
    """Emit compact JSON bridge aligned with website/src/lib/status/native-measurements.ts."""
    all_tasks = schema.load_all_tasks()
    # Index baseline runtime medians per (machine, task).
    by_mt_cell: dict[tuple[str, str, str], dict[str, Any]] = {}
    for c in merged.get("cells", []):
        if c["kind"] == "runtime" and c["phase"] == "exec" and c.get("scale_n") is None:
            by_mt_cell[(c["machine"], c["task"], c["cell_id"])] = c

    records: list[dict[str, Any]] = []
    for c in merged.get("cells", []):
        if c["kind"] != "runtime" or c["phase"] != "exec" or c.get("scale_n") is not None:
            continue
        t_spec = all_tasks.get(c["task"])
        base_cid = c.get("baseline_cell_id")
        base_c = by_mt_cell.get((c["machine"], c["task"], base_cid)) if base_cid else None
        rec: dict[str, Any] = {
            "key": c["task"],
            "name": t_spec.name if t_spec else c["task"],
            "category": t_spec.category if t_spec else "numeric",
            "isClbg": c["task"] in CLBG_KEYS,
            "machine": c["machine"],
            "arch": c.get("arch"),
            "lang": c["lang"],
            "backend": c["backend"],
            "profile": c["profile"],
            "track": c["track"],
            "cellId": c["cell_id"],
            "reps": c["n"],
            "verified": bool(c.get("verified", True)),
            "medianMs": round(float(c["median_ms"]), 4),
            "minMs": round(float(c["min_ms"]), 4),
            "p90Ms": round(float(c["p90_ms"]), 4),
            "ci95Ms": c.get("ci95_ms"),
            "displayMs": c.get("display_ms"),
            "maxRssMb": round(float(c["max_rss_mb"]), 2) if c.get("max_rss_mb") is not None else None,
            "dispGzBytes": c.get("gz_bytes"),
            "elfBytes": c.get("stripped_bytes") or c.get("binary_bytes"),
        }
        if c.get("ratio") is not None:
            rec["ratioVsC"] = round(float(c["ratio"]), 4)
            rec["ratio95"] = [round(float(x), 3) for x in (c.get("ratio_ci95") or [c["ratio"], c["ratio"]])]
            if base_c is not None:
                rec["cMedianMs"] = round(float(base_c["median_ms"]), 4)
                rec["cMinMs"] = round(float(base_c["min_ms"]), 4)
                rec["cP90Ms"] = round(float(base_c["p90_ms"]), 4)
                rec["cMaxRssMb"] = (
                    round(float(base_c["max_rss_mb"]), 2) if base_c.get("max_rss_mb") is not None else None
                )
        records.append(rec)

    return {
        "schema": "bench-suite-status-bridge-v1",
        "generatedAt": merged["generated_at"],
        "machines": merged["machine_scorecard"],
        "records": records,
        "invariance": merged["invariance_analysis"],
        "scaleFuncs": merged["scale_funcs_by_machine"],
    }


GITHUB_CI_SLUG_RE = re.compile(r"^github-ci-[a-z0-9_-]+$")
WORKLOAD_RANK = {"heavy": 3, "bench": 2, "smoke": 1}
ALLOWED_ENV_CLASSES = {"baremetal", "ci-vm", "container", "host"}
PMU_RELIABLE_MIN_COV = 0.90


def _public_machine_labels(scorecard: list[dict[str, Any]]) -> dict[str, str]:
    """Map raw machine slugs to unique, privacy-safe public labels (only github-ci-* passes through)."""
    prelim: list[tuple[str, str]] = []
    counts: dict[str, int] = defaultdict(int)
    for sc in scorecard:
        slug = str(sc.get("slug") or "unknown")
        if GITHUB_CI_SLUG_RE.match(slug):
            base = slug
        else:
            raw_env = str(sc.get("env_class") or "host")
            env = "baremetal" if raw_env == "arm64-baremetal" else (raw_env if raw_env in ALLOWED_ENV_CLASSES else "host")
            arch = re.sub(r"[^a-zA-Z0-9_]+", "", str(sc.get("arch") or "unknown")) or "unknown"
            base = f"{env}-{arch}"
        counts[base] += 1
        prelim.append((slug, base))
    seen: dict[str, int] = defaultdict(int)
    used: set[str] = set()
    out: dict[str, str] = {}
    for slug, base in prelim:
        if counts[base] == 1 and base not in used:
            label = base
        else:
            seen[base] += 1
            label = f"{base}-{seen[base]}"
            while label in used:
                seen[base] += 1
                label = f"{base}-{seen[base]}"
        used.add(label)
        out[slug] = label
    return out


def _choose_suite_workload(cells: list[dict[str, Any]], primary_raw: str) -> str | None:
    """Select the richest comparable runtime workload on the primary machine."""
    counts: dict[str | None, int] = defaultdict(int)
    for c in cells:
        if (
            c.get("machine") == primary_raw
            and c.get("kind") == "runtime"
            and c.get("phase") == "exec"
            and c.get("verified") is not False
        ):
            counts[c.get("workload")] += 1
    if not counts:
        return None
    return max(counts.keys(), key=lambda w: (WORKLOAD_RANK.get(str(w or ""), 0), counts[w]))


def _is_gcc_opt_baseline_cell(cell: dict[str, Any]) -> bool:
    return (
        cell.get("lang") == "c"
        and cell.get("backend") == "gcc"
        and cell.get("profile") == "opt"
        and cell.get("track") == "strict-algo"
        and cell.get("verified") is not False
    )


def _gcc_comparison(cell: dict[str, Any]) -> dict[str, Any] | None:
    """Return the explicit validated c:gcc:opt:strict-algo comparison record, or None."""
    if cell.get("verified") is False:
        return None
    cmp = cell.get("gcc_opt_comparison")
    if not isinstance(cmp, dict):
        return None
    r = cmp.get("ratio")
    if r is None or not math.isfinite(float(r)) or float(r) <= 0.0:
        return None
    return cmp


def _select_suite_cell(
    store: dict[tuple[str, str, str, str, str], dict[str, Any]],
    task: str,
    lang: str,
    bkd: str,
    prof: str,
) -> dict[str, Any] | None:
    """Lookup strict-algo cell, plus explicit verified-track fallback for T4 opt when strict-algo is absent."""
    hit = store.get((task, lang, bkd, prof, "strict-algo"))
    if hit is None and lang in ("disp", "lean4") and prof == "opt":
        hit = store.get((task, lang, bkd, "verified", "verified"))
    return hit


def _build_suite_pareto(
    ordered_tasks: list[str],
    backend_meta: list[dict[str, Any]],
    p_rt: dict[tuple[str, str, str, str, str], dict[str, Any]],
    p_comp: dict[tuple[str, str, str, str, str], dict[str, Any]],
) -> list[dict[str, Any]]:
    pareto_raw: list[dict[str, Any]] = []
    n_total = len(ordered_tasks)
    gcc_ref_comps = [
        float(c["median_ms"])
        for t in ordered_tasks
        for c in [_select_suite_cell(p_comp, t, "c", "gcc", "opt")]
        if c is not None and c.get("median_ms") and float(c["median_ms"]) > 0.0
    ]
    ref_gcc_comp = (
        math.exp(sum(math.log(x) for x in gcc_ref_comps) / len(gcc_ref_comps))
        if gcc_ref_comps
        else None
    )

    for bm in backend_meta:
        lang, bkd = bm["lang"], bm["backend"]
        for mode in ("opt", "dev"):
            ratios: list[float] = []
            comp_ratios: list[float] = []
            rss_vals: list[float] = []
            verified_tasks = 0
            for t in ordered_tasks:
                cc = _select_suite_cell(p_rt, t, lang, bkd, mode)
                if cc is None:
                    continue
                cmp = _gcc_comparison(cc)
                if cmp is None:
                    continue
                ratios.append(float(cmp["ratio"]))
                if cc.get("track") == "verified":
                    verified_tasks += 1
                if cc.get("peak_rss_mb") is not None:
                    rss_vals.append(float(cc["peak_rss_mb"]))
                comp = _select_suite_cell(p_comp, t, lang, bkd, mode)
                if comp and comp.get("median_ms"):
                    ccmp = comp.get("gcc_opt_compile_comparison")
                    if isinstance(ccmp, dict) and _positive_finite(ccmp.get("ratio")):
                        comp_ratios.append(float(ccmp["ratio"]))
            if not ratios:
                continue
            gm = math.exp(sum(math.log(r) for r in ratios) / len(ratios))
            if ref_gcc_comp is not None and len(comp_ratios) == len(ratios):
                comp_gm = math.exp(sum(math.log(r) for r in comp_ratios) / len(comp_ratios))
                med_comp: float | None = ref_gcc_comp * comp_gm
            else:
                med_comp = None
            med_rss = stats._median(rss_vals) if rss_vals else None
            pareto_raw.append(
                {
                    "id": f"{bkd}:{mode}",
                    "lang": lang,
                    "backend": bkd,
                    "label": bm["label"] if mode == "opt" else f"{bm['label']} (dev)",
                    "mode": mode,
                    "safetyTier": bm["safetyTier"],
                    "nTasks": len(ratios),
                    "verifiedTasks": verified_tasks,
                    "geomeanRatio": round(gm, 3),
                    "medianCompileMs": round(med_comp, 2) if med_comp is not None else None,
                    "medianRssMb": round(med_rss, 2) if med_rss is not None else None,
                    "isParetoOptimal": False,
                }
            )

    eligible = [p for p in pareto_raw if p["medianCompileMs"] is not None and p["nTasks"] == n_total]
    frontier_ids = {p["id"] for p in stats.pareto_frontier_2d(eligible, "medianCompileMs", "geomeanRatio")}
    for p in pareto_raw:
        p["isParetoOptimal"] = p["id"] in frontier_ids
    return pareto_raw


def _rel_source_file(raw: Any) -> str | None:
    if not raw:
        return None
    s = str(raw).replace("\\", "/")
    for prefix in ("bench/", "lib/", "examples/"):
        if s.startswith(prefix):
            return s
        idx = s.find("/" + prefix)
        if idx >= 0:
            return s[idx + 1 :]
    return None


def _build_suite_matrix_and_pmu(
    ordered_tasks: list[str],
    backend_meta: list[dict[str, Any]],
    all_tasks: dict[str, Any],
    p_rt: dict[tuple[str, str, str, str, str], dict[str, Any]],
    p_comp: dict[tuple[str, str, str, str, str], dict[str, Any]],
    p_jit: dict[tuple[str, str, str, str], dict[str, Any]],
    p_all_rt: list[dict[str, Any]] | None = None,
    p_all_comp: dict[str, dict[str, Any]] | None = None,
) -> tuple[list[dict[str, Any]], list[dict[str, Any]]]:
    runtime_matrix: list[dict[str, Any]] = []
    pmu_disp_vs_gcc: list[dict[str, Any]] = []
    backend_labels = {(bm["lang"], bm["backend"]): bm["label"] for bm in backend_meta}
    variants_by_task: dict[str, list[dict[str, Any]]] = defaultdict(list)
    comp_by_cid = p_all_comp or {}
    for vc in p_all_rt or []:
        t_id = str(vc.get("task") or "")
        if not t_id or not vc.get("median_ms"):
            continue
        vcmp = _gcc_comparison(vc)
        if vcmp is None:
            continue
        cid = str(vc.get("cell_id") or "")
        vcomp = comp_by_cid.get(cid)
        vr_ci = vcmp.get("ratio_ci95")
        gz_v = vc.get("gz_bytes") or (vcomp.get("gz_bytes") if vcomp else None)
        loc_v = vc.get("loc") or (vcomp.get("loc") if vcomp else None)
        bin_v = vc.get("stripped_bytes") or vc.get("binary_bytes") or (
            (vcomp.get("stripped_bytes") or vcomp.get("binary_bytes")) if vcomp else None
        )
        src_v = _rel_source_file(vc.get("source_file") or (vcomp.get("source_file") if vcomp else None))
        lang_v = str(vc.get("lang") or "")
        bkd_v = str(vc.get("backend") or "")
        var_v = str(vc.get("variant") or (cid.split(":")[5] if cid.count(":") >= 5 else ""))
        variants_by_task[t_id].append(
            {
                "id": cid,
                "lang": lang_v,
                "backend": bkd_v,
                "backendLabel": backend_labels.get((lang_v, bkd_v), bkd_v),
                "profile": str(vc.get("profile") or "opt"),
                "track": str(vc.get("track") or "strict-algo"),
                **({"variant": var_v} if var_v else {}),
                "badges": list(vc.get("badges") or []),
                "ms": round(float(vc["median_ms"]), 3),
                "ratio": round(float(vcmp["ratio"]), 3),
                "ratioCi95": [round(float(vr_ci[0]), 2), round(float(vr_ci[1]), 2)]
                if isinstance(vr_ci, list) and len(vr_ci) == 2
                else None,
                "compileMs": round(float(vcomp["median_ms"]), 1) if vcomp and vcomp.get("median_ms") else None,
                "rssMb": round(float(vc["peak_rss_mb"]), 2) if vc.get("peak_rss_mb") is not None else None,
                "gzBytes": int(gz_v) if gz_v is not None else None,
                "loc": int(loc_v) if loc_v is not None else None,
                "binaryBytes": int(bin_v) if bin_v is not None else None,
                "sourceFile": src_v,
            }
        )

    for t in ordered_tasks:
        gc = p_rt.get((t, "c", "gcc", "opt", "strict-algo"))
        base_ms = float(gc["median_ms"]) if gc and gc.get("median_ms") else None
        t_spec = all_tasks.get(t)
        row_cells: dict[str, dict[str, Any]] = {}
        for bm in backend_meta:
            lang, bkd = bm["lang"], bm["backend"]
            cc = _select_suite_cell(p_rt, t, lang, bkd, "opt")
            if cc is None or not cc.get("median_ms"):
                continue
            comp = _select_suite_cell(p_comp, t, lang, bkd, "opt")
            jit_c = p_jit.get((t, lang, bkd, "opt"))
            jit_w = jit_c.get("jit_warmup") if isinstance(jit_c, dict) else None
            cmp = _gcc_comparison(cc)
            r_ci = cmp.get("ratio_ci95") if cmp else None
            paired_base = cmp.get("baseline_ms") if cmp else None
            gz_b = cc.get("gz_bytes") or (comp.get("gz_bytes") if comp else None)
            loc_n = cc.get("loc") or (comp.get("loc") if comp else None)
            bin_b = cc.get("stripped_bytes") or cc.get("binary_bytes") or (
                (comp.get("stripped_bytes") or comp.get("binary_bytes")) if comp else None
            )
            src_f = _rel_source_file(cc.get("source_file") or (comp.get("source_file") if comp else None))
            row_cells[bkd] = {
                "ms": round(float(cc["median_ms"]), 3),
                "ratio": round(float(cmp["ratio"]), 3) if cmp else None,
                "ratioCi95": [round(float(r_ci[0]), 2), round(float(r_ci[1]), 2)]
                if isinstance(r_ci, list) and len(r_ci) == 2
                else None,
                "pairedBaselineMs": round(float(paired_base), 2) if paired_base is not None else None,
                "compileMs": round(float(comp["median_ms"]), 1) if comp and comp.get("median_ms") else None,
                "rssMb": round(float(cc["peak_rss_mb"]), 2) if cc.get("peak_rss_mb") is not None else None,
                "gzBytes": int(gz_b) if gz_b is not None else None,
                "loc": int(loc_n) if loc_n is not None else None,
                "binaryBytes": int(bin_b) if bin_b is not None else None,
                "track": str(cc.get("track") or "strict-algo"),
                "badges": list(cc.get("badges") or []),
                "sourceFile": src_f,
                "jitSteadyMs": round(float(jit_w["steady_median_ms"]), 2)
                if isinstance(jit_w, dict) and jit_w.get("steady_median_ms") is not None
                else None,
                "jitClass": jit_w.get("classification") if isinstance(jit_w, dict) else None,
            }
        t_variants = sorted(variants_by_task.get(t, []), key=lambda v: (v["ratio"], v["id"]))
        runtime_matrix.append(
            {
                "task": t,
                "name": t_spec.name if t_spec else t,
                "category": t_spec.category if t_spec else "numeric",
                "gccMs": round(base_ms, 3) if base_ms else None,
                "cells": row_cells,
                "variants": t_variants,
            }
        )

        # Hardware PMU comparison: strictly consume Disp's validated same-campaign GCC -O2 comparison record.
        dc = _select_suite_cell(p_rt, t, "disp", "disp", "opt")
        if dc is None:
            continue
        dcmp = _gcc_comparison(dc)
        if dcmp is None or dcmp.get("baseline_ms") is None:
            continue
        gcc_ms = float(dcmp["baseline_ms"])
        gp = dcmp.get("pmu") if isinstance(dcmp.get("pmu"), dict) else {}
        g_cov = dcmp.get("pmu_coverage")
        dp = dc.get("pmu_medians") or {}
        d_amb = dc.get("ambiguity") or {}
        d_cov = d_amb.get("pmu_min_coverage")
        cov_vals = [float(v) for v in (d_cov, g_cov) if v is not None]
        min_cov = min(cov_vals) if cov_vals else None
        g_ins = float(gp.get("instructions") or 0)
        d_ins = float(dp.get("instructions") or 0)
        t_ratio = float(dcmp["ratio"])
        pmu_disp_vs_gcc.append(
            {
                "task": t,
                "gccMs": round(float(gcc_ms), 2),
                "dispMs": round(float(dc["median_ms"]), 2),
                "timeRatio": round(t_ratio, 2),
                "insRatio": round(d_ins / g_ins, 2) if (g_ins > 0 and d_ins > 0) else None,
                "gccCycM": round(float(gp["cycles"]) / 1e6, 2) if gp.get("cycles") else None,
                "dispCycM": round(float(dp["cycles"]) / 1e6, 2) if dp.get("cycles") else None,
                "gccIpc": round(float(gp["ipc"]), 2) if gp.get("ipc") is not None else None,
                "dispIpc": round(float(dp["ipc"]), 2) if dp.get("ipc") is not None else None,
                "gccLlcMpki": round(float(gp["cache_mpki"]), 2) if gp.get("cache_mpki") is not None else None,
                "dispLlcMpki": round(float(dp["cache_mpki"]), 2) if dp.get("cache_mpki") is not None else None,
                "dispBrMissPct": round(float(dp["branch_miss_rate_pct"]), 2)
                if dp.get("branch_miss_rate_pct") is not None
                else None,
                "dispRssMb": round(float(dc["peak_rss_mb"]), 1) if dc.get("peak_rss_mb") is not None else None,
                "dispPmuCoverage": round(float(d_cov), 2) if d_cov is not None else None,
                "gccPmuCoverage": round(float(g_cov), 2) if g_cov is not None else None,
                "pmuCoverage": round(min_cov, 2) if min_cov is not None else None,
                "pmuReliable": bool(min_cov is not None and min_cov >= PMU_RELIABLE_MIN_COV),
                "dominantSource": d_amb.get("dominant_source"),
            }
        )

    return runtime_matrix, pmu_disp_vs_gcc


def _build_suite_scale(
    p_scale: dict[tuple[str, int, str, str, str], dict[str, Any]],
    all_langs: dict[str, Any],
) -> tuple[list[int], list[dict[str, Any]], int | None, str]:
    scale_sizes = sorted({sn for _, sn, _, _, _ in p_scale})
    scale_cfgs = sorted({(l, b, pr) for _, _, l, b, pr in p_scale})
    relevant_cells = [
        c for (ph, _, _, _, _), c in p_scale.items()
        if ph in ("cold-build", "incr-unchanged", "incr-leaf", "incr-shared")
    ]
    use_cpu = bool(relevant_cells) and all(_positive_finite(c.get("cpu_ms")) for c in relevant_cells)
    metric_key = "cpu_ms" if use_cpu else "median_ms"
    scale_rows: list[dict[str, Any]] = []
    all_ns: list[int] = []
    for lang, bkd, prof in scale_cfgs:
        sizes_map: dict[str, dict[str, Any]] = {}
        for sn in scale_sizes:
            cold = p_scale.get(("cold-build", sn, lang, bkd, prof))
            unch = p_scale.get(("incr-unchanged", sn, lang, bkd, prof))
            leaf = p_scale.get(("incr-leaf", sn, lang, bkd, prof))
            shrd = p_scale.get(("incr-shared", sn, lang, bkd, prof))
            present = [x for x in (cold, unch, leaf, shrd) if x is not None]
            if present:
                ns = [int(x["n"]) for x in present if x.get("n") is not None]
                min_n = min(ns) if ns else None
                if min_n is not None:
                    all_ns.append(min_n)
                sizes_map[str(sn)] = {
                    "coldMs": round(float(cold[metric_key]), 1) if cold else None,
                    "incrUnchangedMs": round(float(unch[metric_key]), 1) if unch else None,
                    "incrLeafMs": round(float(leaf[metric_key]), 1) if leaf else None,
                    "incrSharedMs": round(float(shrd[metric_key]), 1) if shrd else None,
                    "n": min_n,
                }
        if sizes_map:
            bspec = all_langs.get(lang).backends.get(bkd) if all_langs.get(lang) else None
            scale_rows.append(
                {
                    "label": f"{bspec.label if bspec else bkd} ({prof})",
                    "lang": lang,
                    "backend": bkd,
                    "profile": prof,
                    "sizes": sizes_map,
                }
            )
    scale_rows.sort(
        key=lambda r: (
            r["sizes"].get(str(scale_sizes[-1]), {}).get("coldMs") if scale_sizes else None
        )
        or 1e9
    )
    return scale_sizes, scale_rows, (min(all_ns) if all_ns else None), ("cpu_ms" if use_cpu else "wall_ms")


def build_status_suite_summary(merged: dict[str, Any]) -> dict[str, Any]:
    """Emit compact, public-safe cross-compiler suite payload for website `/status/`."""
    all_tasks = schema.load_all_tasks()
    all_langs = schema.load_all_langs()
    scorecard = merged.get("machine_scorecard") or []
    slug_map = _public_machine_labels(scorecard)

    cells = [c for c in (merged.get("cells") or []) if c.get("verified") is not False]
    campaigns = merged.get("campaigns") or []
    total_trials = sum(int(c.get("n_raw_rows") or 0) for c in campaigns)
    trials_by_machine: dict[str, int] = defaultdict(int)
    for cp in campaigns:
        trials_by_machine[str(cp.get("machine_slug") or "")] += int(cp.get("n_raw_rows") or 0)

    # Pick primary multi-language machine (most distinct verified backends, tie-break Disp presence).
    backends_by_machine: dict[str, set[str]] = defaultdict(set)
    for c in cells:
        if c.get("kind") == "runtime" and c.get("phase") == "exec":
            backends_by_machine[str(c["machine"])].add(f"{c['lang']}:{c['backend']}")
    primary_raw = (
        max(
            sorted(backends_by_machine.keys()),
            key=lambda m: (len(backends_by_machine[m]), "disp:disp" in backends_by_machine[m], trials_by_machine[m]),
        )
        if backends_by_machine
        else (str(scorecard[0]["slug"]) if scorecard else "unknown")
    )
    chosen_workload = _choose_suite_workload(cells, primary_raw)

    git_rev = ""
    for cp in reversed(sorted(campaigns, key=lambda c: (str(c.get("recorded_at") or ""), str(c.get("campaign_id") or "")))):
        rev = str(cp.get("git_rev") or "")
        if HEX40_RE.match(rev):
            git_rev = rev
            if cp.get("machine_slug") == primary_raw:
                break

    p_rt: dict[tuple[str, str, str, str, str], dict[str, Any]] = {}
    p_comp: dict[tuple[str, str, str, str, str], dict[str, Any]] = {}
    p_comp_paired: dict[tuple[str, str, str, str, str], dict[str, Any]] = {}
    p_all_rt: list[dict[str, Any]] = []
    p_all_comp: dict[str, dict[str, Any]] = {}
    p_jit: dict[tuple[str, str, str, str], dict[str, Any]] = {}
    p_scale_by_task: dict[str, dict[tuple[str, int, str, str, str], dict[str, Any]]] = defaultdict(dict)
    stress_task_ids = {t.id for t in all_tasks.values() if t.kind == "compile-stress"} or {"scale_funcs"}
    rt_by_machine: dict[tuple[str, str, str, str, str], dict[str, Any]] = {}
    wf_rt_by_machine: dict[str, dict[str, float]] = defaultdict(dict)
    matching_recorded_ats: list[str] = []

    for c in cells:
        mach = str(c["machine"])
        task = str(c["task"])
        lang = str(c["lang"])
        bkd = str(c["backend"])
        prof = str(c["profile"])
        track = str(c.get("track") or "")
        kind = str(c["kind"])
        phase = str(c["phase"])
        wl = c.get("workload")
        if mach == primary_raw and task in stress_task_ids and kind == "compile" and c.get("scale_n") is not None:
            p_scale_by_task[task][(phase, int(c["scale_n"]), lang, bkd, prof)] = c
            if c.get("recorded_at"):
                matching_recorded_ats.append(str(c["recorded_at"]))
            continue
        if chosen_workload is not None and wl is not None and wl != chosen_workload:
            continue
        if kind == "runtime" and phase == "exec" and c.get("scale_n") is None:
            if c.get("recorded_at"):
                matching_recorded_ats.append(str(c["recorded_at"]))
            if c.get("median_ms") is not None:
                wf_rt_by_machine[mach][str(c.get("cell_id") or f"{task}:{lang}:{bkd}:{prof}:{track}")] = float(
                    c["median_ms"]
                )
            if mach == primary_raw and task not in stress_task_ids:
                p_all_rt.append(c)
        if kind == "runtime" and phase == "exec" and track in ("strict-algo", "verified"):
            if track == "strict-algo":
                rt_by_machine[(mach, task, lang, bkd, prof)] = c
            if mach == primary_raw:
                p_rt[(task, lang, bkd, prof, track)] = c
        elif mach == primary_raw and kind == "compile" and phase == "cold-build" and task not in stress_task_ids:
            if c.get("cell_id"):
                p_all_comp[str(c["cell_id"])] = c
            if track in ("strict-algo", "verified"):
                p_comp[(task, lang, bkd, prof, track)] = c
                ccmp = c.get("gcc_opt_compile_comparison")
                if isinstance(ccmp, dict) and _positive_finite(ccmp.get("ratio")):
                    p_comp_paired[(task, lang, bkd, prof, track)] = c
        elif mach == primary_raw and kind == "jit_iter" and track == "strict-algo":
            p_jit[(task, lang, bkd, prof)] = c

    for c in (merged.get("paired_compile_overrides") or []):
        if c.get("verified") is False or str(c.get("machine")) != primary_raw:
            continue
        wl = c.get("workload")
        if chosen_workload is not None and wl is not None and wl != chosen_workload:
            continue
        task = str(c["task"])
        track = str(c.get("track") or "")
        ccmp = c.get("gcc_opt_compile_comparison")
        if (
            c.get("kind") == "compile"
            and c.get("phase") == "cold-build"
            and task not in stress_task_ids
            and track in ("strict-algo", "verified")
            and isinstance(ccmp, dict)
            and _positive_finite(ccmp.get("ratio"))
        ):
            p_comp_paired[(task, str(c["lang"]), str(c["backend"]), str(c["profile"]), track)] = c

    latest_recorded_at = max(
        matching_recorded_ats or [str(cp.get("recorded_at") or "") for cp in campaigns if cp.get("recorded_at")],
        default="",
    )

    backend_order = [
        ("zig", "zig"), ("c", "gcc"), ("c", "clang"), ("cpp", "gpp"), ("cpp", "clangpp"),
        ("rust", "rustc"), ("d", "ldc2"), ("c", "tcc"), ("d", "dmd"), ("go", "go"),
        ("csharp", "dotnet"), ("java", "jdk"), ("haskell", "ghc"),
        ("ocaml", "ocamlopt"), ("ocaml", "ocamlc"), ("julia", "julia"),
        ("lean4", "lean"), ("disp", "disp"),
        ("lua", "luajit"), ("node", "node"), ("python", "pypy"),
        ("ruby", "ruby"), ("lua", "lua"), ("python", "cpython"),
    ]
    present_backends = sorted({(l, b) for _, l, b, _, _ in p_rt})
    ordered_backends = [b for b in backend_order if b in present_backends] + [
        b for b in present_backends if b not in backend_order
    ]
    backend_meta = [
        {
            "id": bkd,
            "lang": lang,
            "backend": bkd,
            "label": (all_langs[lang].backends[bkd].label if lang in all_langs and bkd in all_langs[lang].backends else bkd),
            "langLabel": all_langs[lang].label if lang in all_langs else lang,
            "safetyTier": all_langs[lang].safety_tier if lang in all_langs else None,
            "runtimeKind": all_langs[lang].runtime_kind if lang in all_langs else "aot",
        }
        for lang, bkd in ordered_backends
    ]

    preferred_tasks = [
        "binarytrees", "helloworld", "spectralnorm", "knucleotide", "fannkuchredux",
        "lru", "merkletrees", "coro", "nbody", "mandelbrot", "regexredux",
        "pidigits", "json_serde", "fasta", "revcomp",
    ]
    present_tasks = sorted({t for t, _, _, _, _ in p_rt})
    ordered_tasks = [t for t in preferred_tasks if t in present_tasks] + [
        t for t in present_tasks if t not in preferred_tasks
    ]

    pareto_raw = _build_suite_pareto(ordered_tasks, backend_meta, p_rt, p_comp_paired)
    runtime_matrix, pmu_disp_vs_gcc = _build_suite_matrix_and_pmu(
        ordered_tasks, backend_meta, all_tasks, p_rt, p_comp, p_jit, p_all_rt, p_all_comp
    )
    scale_sizes, scale_rows, scale_min_n, scale_metric = _build_suite_scale(p_scale_by_task.get("scale_funcs", {}), all_langs)
    scale_gen_sizes, scale_gen_rows, scale_gen_min_n, scale_gen_metric = _build_suite_scale(p_scale_by_task.get("scale_generics", {}), all_langs)
    scale_typ_sizes, scale_typ_rows, scale_typ_min_n, scale_typ_metric = _build_suite_scale(p_scale_by_task.get("scale_types", {}), all_langs)

    # Cross-arch Rust/GCC comparison strictly via each machine's validated GCC -O2 comparison record.
    arch_machines = [
        str(sc["slug"])
        for sc in scorecard
        if any((str(sc["slug"]), t, "rust", "rustc", "opt") in rt_by_machine for t in ordered_tasks)
    ]
    cross_arch_rows: list[dict[str, Any]] = []
    for t in ordered_tasks:
        ratios_map: dict[str, float] = {}
        for mslug in arch_machines:
            r = rt_by_machine.get((mslug, t, "rust", "rustc", "opt"))
            if r is not None:
                rcmp = _gcc_comparison(r)
                if rcmp is not None:
                    ratios_map[slug_map[mslug]] = round(float(rcmp["ratio"]), 3)
        if len(ratios_map) >= 2:
            cross_arch_rows.append({"task": t, "ratios": ratios_map})

    pub_scorecard: list[dict[str, Any]] = []
    for sc in scorecard:
        raw_slug = str(sc["slug"])
        flags = sc.get("ambiguity_flag_counts") or {}
        top_flags = [
            {"flag": k, "count": int(v)}
            for k, v in sorted(flags.items(), key=lambda kv: (-int(kv[1]), kv[0]))[:4]
        ]
        pub_scorecard.append(
            {
                "machine": slug_map[raw_slug],
                "arch": sc.get("arch", "unknown"),
                "cpuModel": sc.get("cpu_model", "unknown"),
                "envClass": sc.get("env_class", "unknown"),
                "aaHalfWidthPct": sc.get("aa_half_width_pct"),
                "noiseVerdict": sc.get("noise_verdict", "NO_DATA"),
                "intraCvPct": round(float(sc["median_intra_cv"]) * 100.0, 2) if sc.get("median_intra_cv") is not None else None,
                "pmuHwOk": sc.get("pmu_hw_ok"),
                "pmuMultiplexed": bool(flags.get("pmu-multiplexed")),
                "pmuReason": sc.get("pmu_reason"),
                "ghzCvPct": round(float(sc["median_ghz_cv"]) * 100.0, 1) if sc.get("median_ghz_cv") is not None else None,
                "topFlags": top_flags,
                "campaigns": int(sc.get("campaigns") or 0),
                "trials": int(trials_by_machine.get(raw_slug, 0)),
            }
        )

    # Compute rank correlations strictly over the same verified, workload-filtered runtime population.
    rank_corrs: list[dict[str, Any]] = []
    wf_slugs = sorted(wf_rt_by_machine.keys())
    for i, m1 in enumerate(wf_slugs):
        c1 = wf_rt_by_machine[m1]
        for m2 in wf_slugs[i + 1 :]:
            c2 = wf_rt_by_machine[m2]
            shared = sorted(set(c1.keys()) & set(c2.keys()))
            if len(shared) < 2:
                continue
            xs = [c1[k] for k in shared]
            ys = [c2[k] for k in shared]
            rho = stats.spearman_corr(xs, ys)
            tau = stats.kendall_tau_b(xs, ys)
            rank_corrs.append(
                {
                    "a": slug_map.get(m1, m1),
                    "b": slug_map.get(m2, m2),
                    "nShared": len(shared),
                    "spearmanRho": round(float(rho), 4) if rho is not None else None,
                    "kendallTau": round(float(tau), 4) if tau is not None else None,
                }
            )

    active_stress = [
        t for t, rows in (
            ("scale_funcs", scale_rows),
            ("scale_generics", scale_gen_rows),
            ("scale_types", scale_typ_rows),
        )
        if rows
    ]
    task_coverage = [
        {
            "id": t,
            "name": all_tasks[t].name if t in all_tasks else t,
            "category": all_tasks[t].category if t in all_tasks else ("compile-stress" if t in stress_task_ids else "numeric"),
            "kind": all_tasks[t].kind if t in all_tasks else ("compile" if t in stress_task_ids else "runtime"),
        }
        for t in ordered_tasks + active_stress
    ]

    props_measured = [
        "Runtime wall time (CLOCK_MONOTONIC_RAW, RCBD + Mytkowicz BENCH_PAD, same-campaign paired ratios & 95% hierarchical bootstrap CI)",
        "Peak RSS (wait4) & cgroup v2 memory.peak + binary / gzipped source size",
        "Ambiguity budget (embedded A/A twin noise floor, DVFS effective GHz CV, OS preemptions, CPU/wall ratio, thermal drift, hypervisor steal)",
    ]
    if scale_rows or scale_gen_rows or scale_typ_rows or any(p["medianCompileMs"] is not None for p in pareto_raw):
        stress_lbl = ", ".join(active_stress) if active_stress else "scale_funcs"
        props_measured.insert(
            1,
            f"Cold compile time, check-only latency & incremental rebuilds (unchanged / leaf / shared / bad-edit on {stress_lbl})",
        )
    if any(sc.get("pmu_hw_ok") for sc in scorecard):
        props_measured.append(
            "Linux perf_event_open HW counters (retired instructions, CPU cycles, IPC, LLC cache MPKI, branch miss %, multiplexing coverage)"
        )
    if p_jit:
        props_measured.append("V8 JIT multi-iteration changepoint classification vs. cold CLI startup")
    if rank_corrs:
        props_measured.append("Cross-machine rank correlation (Spearman ρ, Kendall τ, shared-cell counts)")

    payload: dict[str, Any] = {
        "schema": "bench-suite-status-v1",
        "workload": chosen_workload or "unknown",
        "generatedAt": merged["generated_at"],
        "latestRecordedAt": latest_recorded_at,
        "gitRev": git_rev,
        "totalTrials": total_trials,
        "nMachines": merged["n_machines"],
        "nCampaigns": merged["n_campaigns"],
        "primaryMachine": slug_map.get(primary_raw, primary_raw),
        "coverage": {
            "tasks": task_coverage,
            "backends": backend_meta,
            "tracks": sorted({str(c.get("track") or "") for c in cells if c.get("track")}),
            "profiles": sorted({str(c.get("profile") or "") for c in cells if c.get("profile")}),
            "scaleSizes": scale_sizes,
            "propertiesMeasured": props_measured,
        },
        "machineScorecard": pub_scorecard,
        "rankCorrelations": rank_corrs,
        "pareto": pareto_raw,
        "runtimeMatrix": runtime_matrix,
        "pmuDispVsGcc": pmu_disp_vs_gcc,
        "crossArch": {
            "machines": [slug_map[m] for m in arch_machines],
            "rows": cross_arch_rows,
        },
        "scaleFuncs": {
            "sizes": scale_sizes,
            "minTrials": scale_min_n,
            "metric": scale_metric,
            "rows": scale_rows,
        },
    }
    if scale_gen_rows:
        payload["scaleGenerics"] = {"sizes": scale_gen_sizes, "minTrials": scale_gen_min_n, "metric": scale_gen_metric, "rows": scale_gen_rows}
    if scale_typ_rows:
        payload["scaleTypes"] = {"sizes": scale_typ_sizes, "minTrials": scale_typ_min_n, "metric": scale_typ_metric, "rows": scale_typ_rows}
    return payload


def _positive_finite(v: Any) -> bool:
    return isinstance(v, (int, float)) and not isinstance(v, bool) and math.isfinite(float(v)) and float(v) > 0.0


def check_suite_upgrade(incoming: dict[str, Any], current: dict[str, Any]) -> tuple[bool, list[str]]:
    """Return (ok, reasons) verifying incoming bench-suite-status-v1 does not downgrade current across any view."""
    reasons: list[str] = []
    if incoming.get("schema") != "bench-suite-status-v1":
        return False, [f"unexpected schema: {incoming.get('schema')!r}"]

    cov = incoming.get("coverage") or {}
    if not isinstance(cov.get("tasks"), list) or not cov["tasks"]:
        reasons.append("missing coverage.tasks")
    if not isinstance(cov.get("backends"), list) or not cov["backends"]:
        reasons.append("missing coverage.backends")
    if not isinstance(incoming.get("machineScorecard"), list) or not incoming["machineScorecard"]:
        reasons.append("missing machineScorecard")

    inc_wl = WORKLOAD_RANK.get(str(incoming.get("workload") or ""), 0)
    cur_wl = WORKLOAD_RANK.get(str(current.get("workload") or ""), 0)
    if inc_wl < cur_wl:
        reasons.append(f"workload downgrade: {incoming.get('workload')!r} < {current.get('workload')!r}")

    inc_rec = str(incoming.get("latestRecordedAt") or "")
    cur_rec = str(current.get("latestRecordedAt") or "")
    if not inc_rec or (cur_rec and inc_rec < cur_rec):
        reasons.append(f"stale latestRecordedAt: {inc_rec!r} < {cur_rec!r}")

    def _matrix_pairs(p: dict[str, Any]) -> set[tuple[str, str]]:
        return {
            (str(r.get("task")), str(bk))
            for r in (p.get("runtimeMatrix") or [])
            for bk, c in (r.get("cells") or {}).items()
            if isinstance(c, dict) and _positive_finite(c.get("ratio"))
        }

    def _pareto_ids(p: dict[str, Any]) -> set[str]:
        return {
            str(pt.get("id"))
            for pt in (p.get("pareto") or [])
            if isinstance(pt, dict) and _positive_finite(pt.get("geomeanRatio"))
        }

    def _pmu_tasks(p: dict[str, Any]) -> set[str]:
        return {str(r.get("task")) for r in (p.get("pmuDispVsGcc") or []) if isinstance(r, dict) and r.get("task")}

    def _cross_arch_pairs(p: dict[str, Any]) -> set[tuple[str, str]]:
        ca = p.get("crossArch") or {}
        return {
            (str(r.get("task")), str(m))
            for r in (ca.get("rows") or [])
            for m, v in (r.get("ratios") or {}).items()
            if _positive_finite(v)
        }

    def _rank_pairs(p: dict[str, Any]) -> set[tuple[str, str]]:
        return {
            tuple(sorted((str(rc.get("a")), str(rc.get("b")))))
            for rc in (p.get("rankCorrelations") or [])
            if isinstance(rc, dict)
            and isinstance(rc.get("nShared"), int)
            and rc["nShared"] >= 2
            and rc.get("spearmanRho") is not None
            and rc.get("kendallTau") is not None
        }

    inc_hosts = len(incoming.get("machineScorecard") or [])
    cur_hosts = len(current.get("machineScorecard") or [])
    if inc_hosts < cur_hosts:
        reasons.append(f"host count downgrade: {inc_hosts} < {cur_hosts}")

    def _scale_keys(p: dict[str, Any], field: str, metric: str = "coldMs") -> set[tuple[str, str, str]]:
        sf = p.get(field) or {}
        return {
            (str(r.get("backend")), str(r.get("profile")), str(sz))
            for r in (sf.get("rows") or [])
            for sz, e in (r.get("sizes") or {}).items()
            if isinstance(e, dict) and _positive_finite(e.get(metric))
        }

    checks = [
        ("runtimeMatrix pairs", _matrix_pairs(current), _matrix_pairs(incoming)),
        ("pareto IDs", _pareto_ids(current), _pareto_ids(incoming)),
        ("pmuDispVsGcc tasks", _pmu_tasks(current), _pmu_tasks(incoming)),
        ("crossArch pairs", _cross_arch_pairs(current), _cross_arch_pairs(incoming)),
        ("rankCorrelations pairs", _rank_pairs(current), _rank_pairs(incoming)),
        ("scaleFuncs entries", _scale_keys(current, "scaleFuncs", "coldMs"), _scale_keys(incoming, "scaleFuncs", "coldMs")),
        ("scaleFuncs incrLeaf entries", _scale_keys(current, "scaleFuncs", "incrLeafMs"), _scale_keys(incoming, "scaleFuncs", "incrLeafMs")),
        ("scaleFuncs incrShared entries", _scale_keys(current, "scaleFuncs", "incrSharedMs"), _scale_keys(incoming, "scaleFuncs", "incrSharedMs")),
        ("scaleGenerics entries", _scale_keys(current, "scaleGenerics", "coldMs"), _scale_keys(incoming, "scaleGenerics", "coldMs")),
        ("scaleGenerics incrLeaf entries", _scale_keys(current, "scaleGenerics", "incrLeafMs"), _scale_keys(incoming, "scaleGenerics", "incrLeafMs")),
        ("scaleGenerics incrShared entries", _scale_keys(current, "scaleGenerics", "incrSharedMs"), _scale_keys(incoming, "scaleGenerics", "incrSharedMs")),
        ("scaleTypes entries", _scale_keys(current, "scaleTypes", "coldMs"), _scale_keys(incoming, "scaleTypes", "coldMs")),
        ("scaleTypes incrLeaf entries", _scale_keys(current, "scaleTypes", "incrLeafMs"), _scale_keys(incoming, "scaleTypes", "incrLeafMs")),
        ("scaleTypes incrShared entries", _scale_keys(current, "scaleTypes", "incrSharedMs"), _scale_keys(incoming, "scaleTypes", "incrSharedMs")),
    ]
    for label, cur_set, inc_set in checks:
        if cur_set and not cur_set.issubset(inc_set):
            missing = len(cur_set - inc_set)
            reasons.append(f"lost {missing} {label}")
    if not _matrix_pairs(incoming):
        reasons.append("empty valid runtimeMatrix")

    return (len(reasons) == 0), reasons


def _row_to_native_sample(row: dict[str, Any]) -> list[int]:
    wall_us = max(1, int(round(float(row["wall_ns"]) / 1000.0)))
    rss_kib = max(0, int(round(float(row.get("peak_rss_kib") or 0))))
    cpu_us = max(
        0,
        int(round(float(row.get("cpu_user_us") or 0) + float(row.get("cpu_sys_us") or 0))),
    )
    return [wall_us, rss_kib, cpu_us]


def _normalize_repo_relpath(raw_path: str | None) -> str | None:
    if not raw_path:
        return None
    p = Path(raw_path)
    if p.is_absolute():
        try:
            return p.resolve().relative_to(schema.REPO_ROOT.resolve()).as_posix()
        except ValueError:
            return p.as_posix()
    return p.as_posix()


def _detect_node_version(fallback: str) -> str:
    node = shutil.which("node")
    if node:
        try:
            out = subprocess.check_output([node, "--version"], text=True, timeout=5).strip()
            if out:
                return out
        except Exception:
            pass
    return fallback


def _detect_git_head() -> str:
    try:
        rev = subprocess.check_output(
            ["git", "rev-parse", "HEAD"], cwd=schema.REPO_ROOT, text=True, stderr=subprocess.DEVNULL, timeout=5
        ).strip()
        if HEX40_RE.match(rev):
            return rev
    except Exception:
        pass
    return ""


def _format_native_params(
    canonical: dict[str, Any],
    workload: schema.WorkloadSpec | None,
) -> tuple[str, str]:
    cli_arg = workload.arg if workload is not None else str(canonical["defaultCliArg"])
    stdin_arg = workload.stdin_arg if (workload is not None and workload.stdin_arg) else ""
    tmpl = str(canonical["defaultParams"])
    if canonical["key"] == "helloworld":
        return "fresh process", ""
    if "{stdin_arg}" in tmpl:
        val = stdin_arg or cli_arg or "default"
        return tmpl.format(stdin_arg=val), cli_arg
    if "{arg}" in tmpl:
        val = cli_arg or str(canonical["defaultCliArg"])
        return tmpl.format(arg=val), cli_arg
    return tmpl, cli_arg


def _select_disp_cell_id(
    task_key: str,
    available_cids: set[str],
    disp_profile: str,
    track: str,
) -> str | None:
    candidates: list[str] = []
    if task_key == "helloworld":
        candidates.extend(
            [
                f"{task_key}:disp:disp:verified:verified",
                f"{task_key}:disp:disp:{disp_profile}:verified",
                f"{task_key}:disp:disp:{disp_profile}:{track}",
            ]
        )
    else:
        candidates.append(f"{task_key}:disp:disp:{disp_profile}:{track}")
    for cid in candidates:
        if cid in available_cids:
            return cid
    # Fallback for alternative Disp backend IDs (e.g., synthetic shards using disp:native:...).
    target_pairs = (
        [("verified", "verified"), (disp_profile, "verified"), (disp_profile, track)]
        if task_key == "helloworld"
        else [(disp_profile, track)]
    )
    for prof, trk in target_pairs:
        for cid in sorted(available_cids):
            parts = cid.split(":")
            if len(parts) == 5 and parts[0] == task_key and parts[1] == "disp" and parts[3] == prof and parts[4] == trk:
                return cid
    return None


def _select_c_cell_id(
    task_key: str,
    available_cids: set[str],
    c_backend: str,
    c_profile: str,
) -> str | None:
    exact = f"{task_key}:c:{c_backend}:{c_profile}:strict-algo"
    if exact in available_cids:
        return exact
    return None


def build_status_native_run(
    runs_dir: Path,
    *,
    machine_slug: str | None = None,
    disp_profile: str = "opt",
    c_backend: str = "gcc",
    c_profile: str = "opt",
    track: str = "strict-algo",
) -> dict[str, Any]:
    """Build a NativeRun v2 artifact compatible with website/src/lib/status/native-measurements.ts."""
    runs_dir = Path(runs_dir)
    campaign_dirs = discover_campaigns(runs_dir)
    all_tasks = schema.load_all_tasks()
    all_langs = schema.load_all_langs()
    disp_impls_by_task: dict[str, schema.ImplSpec] = {}
    for imp in schema.discover_impls(langs=["disp"]):
        if imp.task not in disp_impls_by_task or imp.track in (track, "verified"):
            disp_impls_by_task[imp.task] = imp

    # Load campaign manifests + raw runtime rows grouped by machine slug.
    campaigns_by_machine: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for cdir in campaign_dirs:
        manifest_p = cdir / "manifest.json"
        raw_p = schema.find_raw_jsonl(cdir)
        if not manifest_p.is_file() or raw_p is None:
            continue
        manifest = json.loads(manifest_p.read_text())
        slug = manifest.get("machine", {}).get("slug") or cdir.parent.name
        rows: list[dict[str, Any]] = []
        for _lineno, line in schema.iter_raw_jsonl(raw_p):
            r = json.loads(line)
            if (
                r.get("kind") == "runtime"
                and r.get("phase") == "exec"
                and r.get("scale_n") is None
                and not bool(r.get("is_aa_twin", False))
                and r.get("exit_code", 0) == 0
                and r.get("wall_ns") is not None
            ):
                rows.append(r)
        campaigns_by_machine[slug].append(
            {
                "dir": cdir,
                "campaign_id": str(manifest.get("campaign_id") or cdir.name),
                "recorded_at": str(manifest.get("recorded_at") or ""),
                "manifest": manifest,
                "rows": rows,
            }
        )

    warnings: list[str] = []
    if machine_slug is not None:
        selected_slug = machine_slug
        selected_campaigns = campaigns_by_machine.get(selected_slug, [])
        if not selected_campaigns:
            warnings.append(f"no campaigns found for machine '{selected_slug}'")
    elif campaigns_by_machine:
        def _machine_rank(slug: str) -> tuple[int, int, str]:
            camps = campaigns_by_machine[slug]
            cids = {str(r.get("cell_id", "")) for cp in camps for r in cp["rows"]}
            matched_tasks = 0
            for ct in CANONICAL_NATIVE_TASKS:
                k = ct["key"]
                if _select_disp_cell_id(k, cids, disp_profile, track) and _select_c_cell_id(k, cids, c_backend, c_profile):
                    matched_tasks += 1
            latest = max(camps, key=lambda cp: (cp["recorded_at"], cp["campaign_id"]))
            env_bonus = 1 if latest["manifest"].get("machine", {}).get("env_class") == "baremetal" else 0
            return (matched_tasks, env_bonus, latest["recorded_at"])

        selected_slug = max(sorted(campaigns_by_machine.keys()), key=_machine_rank)
        selected_campaigns = campaigns_by_machine[selected_slug]
    else:
        selected_slug = "unknown"
        selected_campaigns = []
        warnings.append(f"no campaign shards found under {runs_dir}")

    ordered_campaigns = sorted(
        selected_campaigns,
        key=lambda cp: (cp["recorded_at"], cp["campaign_id"]),
    )

    latest_manifest: dict[str, Any] = ordered_campaigns[-1]["manifest"] if ordered_campaigns else {}
    merged_toolchains: dict[str, dict[str, Any]] = {}
    for cp in ordered_campaigns:
        merged_toolchains.update(cp["manifest"].get("toolchains") or {})

    # Extract top-level NativeRun metadata.
    mach = latest_manifest.get("machine", {}) if isinstance(latest_manifest.get("machine"), dict) else {}
    recorded_at = str(
        latest_manifest.get("recorded_at")
        or datetime.now(timezone.utc).isoformat().replace("+00:00", "Z")
    )
    revision = str(latest_manifest.get("git_rev") or "")
    if not HEX40_RE.match(revision):
        detected_rev = _detect_git_head()
        if detected_rev:
            revision = detected_rev
        else:
            warnings.append(f"revision '{revision}' is not a valid 40-hex git SHA")

    harness_sha = str(latest_manifest.get("harness_sha256") or "")
    if not HEX64_RE.match(harness_sha):
        h_files = [
            Path(__file__).resolve().parent / name
            for name in ("measure.c", "runner.py", "schema.py", "aggregate.py")
            if (Path(__file__).resolve().parent / name).is_file()
        ]
        if h_files:
            harness_sha = schema.sha256_files(h_files)

    compiler_sha = ""
    for tc_key in ("disp:disp", *(k for k in sorted(merged_toolchains) if k.startswith("disp:"))):
        tc = merged_toolchains.get(tc_key)
        if tc and HEX64_RE.match(str(tc.get("binary_sha256") or "")):
            compiler_sha = str(tc["binary_sha256"])
            break
    if not compiler_sha:
        disp_bin = schema.resolve_disp_binary()
        if disp_bin is not None and disp_bin.is_file():
            compiler_sha = schema.sha256_file(disp_bin)
    if not HEX64_RE.match(compiler_sha):
        warnings.append("missing valid 64-hex compilerSha256 for Disp")

    c_tc = merged_toolchains.get(f"c:{c_backend}") or {}
    c_compiler_label = str(c_tc.get("version") or f"{c_backend} ({c_profile})")
    c_flags: list[str] = []
    c_lang = all_langs.get("c")
    if c_lang and c_backend in c_lang.backends and c_profile in c_lang.backends[c_backend].profiles:
        c_prof = c_lang.backends[c_backend].profiles[c_profile]
        c_flags = [tok for tok in c_prof.build_cmd[1:] if tok.startswith("-")]
    if not c_flags:
        c_flags = ["-O2"]

    kernel_parts = str(mach.get("kernel") or "").split(".")
    kernel_short = ".".join(kernel_parts[:2]) if kernel_parts and kernel_parts[0] else ""
    arch_str = str(mach.get("arch") or "x86_64")
    arch_short = "x64" if arch_str == "x86_64" else arch_str
    system_str = f"linux {arch_short} {kernel_short}".strip()
    warmups = int((latest_manifest.get("config") or {}).get("warmups", 1))

    # Build records for canonical 11 tasks in exact native-measurements.ts order.
    records: list[dict[str, Any]] = []
    missing_tasks: list[str] = []
    under_30_tasks: list[str] = []

    for ct in CANONICAL_NATIVE_TASKS:
        key = ct["key"]
        t_spec = all_tasks.get(key)

        # Find latest campaign containing Disp rows for this task to anchor cell_id & workload.
        disp_cid: str | None = None
        c_cid: str | None = None
        target_workload: str | None = None
        latest_disp_meta: dict[str, Any] = {}
        latest_c_meta: dict[str, Any] = {}
        latest_disp_rev: str | None = None

        for cp in reversed(ordered_campaigns):
            cids = {str(r.get("cell_id", "")) for r in cp["rows"] if r.get("task") == key}
            if disp_cid is None:
                cand_d = _select_disp_cell_id(key, cids, disp_profile, track)
                if cand_d is not None:
                    disp_cid = cand_d
                    d_rows_here = [r for r in cp["rows"] if r.get("cell_id") == disp_cid]
                    target_workload = str(d_rows_here[-1].get("workload") or "") or None
                    latest_disp_meta = dict((cp["manifest"].get("cells") or {}).get(disp_cid) or {})
                    latest_disp_rev = str(cp["manifest"].get("git_rev") or "")
            if c_cid is None:
                cand_c = _select_c_cell_id(key, cids, c_backend, c_profile)
                if cand_c is not None:
                    c_cid = cand_c
                    latest_c_meta = dict((cp["manifest"].get("cells") or {}).get(c_cid) or {})
            if disp_cid is not None and c_cid is not None:
                break

        if disp_cid is None:
            missing_tasks.append(key)
            continue

        # Refresh latest_c_meta from the latest campaign matching target_workload if available.
        if c_cid is not None and target_workload is not None:
            for cp in reversed(ordered_campaigns):
                if any(
                    r.get("cell_id") == c_cid and (r.get("workload") == target_workload)
                    for r in cp["rows"]
                ):
                    latest_c_meta = dict((cp["manifest"].get("cells") or {}).get(c_cid) or {})
                    break

        def _row_matches_wl(r: dict[str, Any]) -> bool:
            return target_workload is None or r.get("workload") == target_workload

        # 1. Try pairing by (campaign_id, block, round) across campaigns that ran both Disp & C.
        paired_camps: list[tuple[int, dict[str, Any], list[tuple[list[int], list[int]]]]] = []
        if c_cid is not None:
            for ci, cp in enumerate(ordered_campaigns):
                d_by_br: dict[tuple[int, int], list[dict[str, Any]]] = defaultdict(list)
                c_by_br: dict[tuple[int, int], list[dict[str, Any]]] = defaultdict(list)
                for r in cp["rows"]:
                    if not _row_matches_wl(r):
                        continue
                    cid = r.get("cell_id")
                    if cid == disp_cid:
                        d_by_br[(int(r.get("block", 0)), int(r.get("round", 0)))].append(r)
                    elif cid == c_cid:
                        c_by_br[(int(r.get("block", 0)), int(r.get("round", 0)))].append(r)
                common_br = sorted(set(d_by_br.keys()) & set(c_by_br.keys()))
                pairs: list[tuple[list[int], list[int]]] = []
                for br in common_br:
                    dl = sorted(d_by_br[br], key=lambda r: int(r.get("order_in_round", 0)))
                    cl = sorted(c_by_br[br], key=lambda r: int(r.get("order_in_round", 0)))
                    for dr, cr in zip(dl, cl):
                        pairs.append((_row_to_native_sample(dr), _row_to_native_sample(cr)))
                if pairs:
                    paired_camps.append((ci, cp, pairs))

        samples: list[list[int]] = []
        c_samples: list[list[int]] | None = None

        if paired_camps:
            # Prefer latest paired campaign if it already has >= 30 pairs; otherwise pool
            # paired campaigns matching the same git_rev and workload.
            _, latest_cp, latest_pairs = paired_camps[-1]
            if len(latest_pairs) >= 30:
                chosen_pairs = latest_pairs
            else:
                chosen_pairs = []
                for _, cp, pairs in paired_camps:
                    if not latest_disp_rev or str(cp["manifest"].get("git_rev") or "") == latest_disp_rev:
                        chosen_pairs.extend(pairs)
                if not chosen_pairs:
                    chosen_pairs = latest_pairs
            samples = [p[0] for p in chosen_pairs]
            c_samples = [p[1] for p in chosen_pairs]
            latest_disp_meta = dict((latest_cp["manifest"].get("cells") or {}).get(disp_cid) or latest_disp_meta)
            latest_c_meta = dict((latest_cp["manifest"].get("cells") or {}).get(c_cid) or latest_c_meta)
        else:
            # Fallback: positional zip if Disp and C ran in separate campaigns (or Disp-only).
            disp_rows: list[dict[str, Any]] = []
            for cp in reversed(ordered_campaigns):
                dr = [r for r in cp["rows"] if r.get("cell_id") == disp_cid and _row_matches_wl(r)]
                if dr:
                    dr.sort(key=lambda r: (int(r.get("block", 0)), int(r.get("round", 0)), int(r.get("order_in_round", 0))))
                    disp_rows = dr
                    latest_disp_meta = dict((cp["manifest"].get("cells") or {}).get(disp_cid) or latest_disp_meta)
                    break
            c_rows: list[dict[str, Any]] = []
            if c_cid is not None:
                for cp in reversed(ordered_campaigns):
                    cr = [r for r in cp["rows"] if r.get("cell_id") == c_cid and _row_matches_wl(r)]
                    if cr:
                        cr.sort(key=lambda r: (int(r.get("block", 0)), int(r.get("round", 0)), int(r.get("order_in_round", 0))))
                        c_rows = cr
                        latest_c_meta = dict((cp["manifest"].get("cells") or {}).get(c_cid) or latest_c_meta)
                        break
            if disp_rows and c_rows:
                n_zip = min(len(disp_rows), len(c_rows))
                samples = [_row_to_native_sample(r) for r in disp_rows[:n_zip]]
                c_samples = [_row_to_native_sample(r) for r in c_rows[:n_zip]]
            else:
                samples = [_row_to_native_sample(r) for r in disp_rows]
                c_samples = None
                warnings.append(f"{key}: missing C baseline partner ({c_backend}:{c_profile}:strict-algo)")

        if len(samples) < 30:
            under_30_tasks.append(f"{key} ({len(samples)})")

        wl_spec = (
            t_spec.workloads.get(target_workload)
            if (t_spec is not None and target_workload is not None)
            else (t_spec.workloads.get("bench") or t_spec.workloads.get("smoke") if t_spec else None)
        )
        params_str, cli_arg = _format_native_params(ct, wl_spec)

        source_file = _normalize_repo_relpath(latest_disp_meta.get("source_file"))
        if not source_file and key in disp_impls_by_task:
            source_file = _normalize_repo_relpath(str(disp_impls_by_task[key].entry))
        if not source_file:
            source_file = str(ct["defaultSourceFile"])

        src_disk = (schema.REPO_ROOT / source_file) if source_file else None
        source_sha = str(latest_disp_meta.get("source_sha256") or "")
        if not HEX64_RE.match(source_sha) and src_disk is not None and src_disk.is_file():
            source_sha = schema.sha256_file(src_disk)
        binary_sha = str(latest_disp_meta.get("binary_sha256") or "")
        c_binary_sha = str(latest_c_meta.get("binary_sha256") or "")
        stdout_sha = str(
            latest_disp_meta.get("stdout_sha256")
            or latest_c_meta.get("stdout_sha256")
            or (wl_spec.expected_sha256 if wl_spec and wl_spec.expected_sha256 else "")
            or ""
        )
        stdin_sha = str(
            latest_disp_meta.get("stdin_sha256")
            or latest_c_meta.get("stdin_sha256")
            or (wl_spec.stdin_sha256 if wl_spec and wl_spec.stdin_sha256 else "")
            or ""
        )

        disp_gz = latest_disp_meta.get("gz_bytes")
        if disp_gz is None and src_disk is not None and src_disk.is_file():
            disp_gz = schema.gzip_bytes_multi([src_disk])
        disp_gz_bytes = int(disp_gz or 0)
        elf_bytes = int(latest_disp_meta.get("stripped_bytes") or latest_disp_meta.get("binary_bytes") or 0)

        sample_out = str(
            latest_disp_meta.get("sample_output")
            or latest_c_meta.get("sample_output")
            or ("Hello world!" if key == "helloworld" else (f"sha256:{stdout_sha[:12]}" if stdout_sha else ""))
        )

        cat = (
            t_spec.category
            if (t_spec and t_spec.category in ("startup", "numeric", "allocation", "text-io"))
            else ct["category"]
        )
        c_entry = "helloworld-c" if key == "helloworld" else f"{key}-{c_backend}-{c_profile}"

        rec: dict[str, Any] = {
            "key": key,
            "name": t_spec.name if t_spec else ct["name"],
            "category": cat,
            "isClbg": bool(ct["isClbg"]),
            "workers": 1,
            "cWorkers": 1,
            "cEntry": c_entry,
            "sourceFile": source_file,
            "params": params_str,
            "cliArg": cli_arg,
            "sourceSha256": source_sha,
            "binarySha256": binary_sha,
            **({"cBinarySha256": c_binary_sha} if c_samples is not None else {}),
            **({"stdinSha256": stdin_sha} if (key in STDIN_REQUIRED_TASKS or stdin_sha) else {}),
            "stdoutSha256": stdout_sha,
            "dispGzBytes": disp_gz_bytes,
            "elfBytes": elf_bytes,
            "sampleOutput": sample_out,
            "samples": samples,
            **({"cSamples": c_samples} if c_samples is not None else {}),
        }

        missing_hashes = [
            hname
            for hname, hval in (
                ("sourceSha256", source_sha),
                ("binarySha256", binary_sha),
                ("stdoutSha256", stdout_sha),
                *( [("cBinarySha256", c_binary_sha)] if c_samples is not None else [] ),
                *( [("stdinSha256", stdin_sha)] if key in STDIN_REQUIRED_TASKS else [] ),
            )
            if not HEX64_RE.match(hval)
        ]
        if missing_hashes:
            warnings.append(f"{key}: missing valid 64-hex {', '.join(missing_hashes)}")

        records.append(rec)

    if missing_tasks:
        warnings.append(f"missing canonical tasks ({len(missing_tasks)}/11): {', '.join(missing_tasks)}")
    if under_30_tasks:
        warnings.append(f"tasks with < 30 samples (matchedResults requires >= 30): {', '.join(under_30_tasks)}")

    if warnings:
        for w in warnings:
            print(f"[aggregate] WARN native-status export ({selected_slug}): {w}", file=sys.stderr)

    return {
        "version": 2,
        "recordedAt": recorded_at,
        "revision": revision,
        "harnessSha256": harness_sha,
        "compilerSha256": compiler_sha,
        "machine": {
            "cpu": str(mach.get("cpu_model") or "unknown"),
            "logicalCpus": int(mach.get("logical_cpus") or 1),
            "cThreads": 1,
            "system": system_str,
            "compiler": c_compiler_label,
            "flags": c_flags,
            "node": _detect_node_version(str(mach.get("hostname") or selected_slug)),
        },
        "warmups": warmups,
        "order": "alternating, Disp first",
        "units": "wall us, peak RSS KiB, CPU us",
        "records": records,
    }


def _esc(val: Any) -> str:
    return html.escape(str(val), quote=True)


def _fmt_num(val: Any, digits: int = 3, suffix: str = "") -> str:
    if val is None:
        return "—"
    try:
        fv = float(val)
        if not math.isfinite(fv):
            return "—"
        return f"{fv:.{digits}f}{suffix}"
    except (TypeError, ValueError):
        return _esc(val)


def _lang_color(lang: str, color_map: dict[str, str]) -> str:
    if lang not in color_map:
        color_map[lang] = PALETTE[len(color_map) % len(PALETTE)]
    return color_map[lang]


def _render_pareto_svg(merged: dict[str, Any], color_map: dict[str, str]) -> str:
    """Inline log-log SVG scatter of Compile Time vs Runtime Speed with dev->opt->max->verified trajectories."""
    compile_map: dict[tuple[str, str], dict[str, Any]] = {}
    runtime_map: dict[tuple[str, str], dict[str, Any]] = {}
    for c in merged.get("cells", []):
        if c.get("scale_n") is not None:
            continue
        key = (c["machine"], c["cell_id"])
        if c["kind"] == "compile" and c["phase"] == "cold-build":
            compile_map[key] = c
        elif c["kind"] == "runtime" and c["phase"] == "exec":
            runtime_map[key] = c

    pts: list[dict[str, Any]] = []
    for key, rt in runtime_map.items():
        if key not in compile_map:
            continue
        cm = compile_map[key]
        if cm["median_ms"] <= 0 or rt["median_ms"] <= 0:
            continue
        pts.append(
            {
                "machine": rt["machine"],
                "task": rt["task"],
                "lang": rt["lang"],
                "backend": rt["backend"],
                "profile": rt["profile"],
                "track": rt["track"],
                "cell_id": rt["cell_id"],
                "x": float(cm["median_ms"]),
                "y": float(rt["median_ms"]),
            }
        )

    if not pts:
        return '<div class="empty">No paired compile + runtime cells available for Pareto scatter.</div>'

    w, h = 860, 420
    ml, mr, mt, mb = 72, 160, 28, 52
    pw, ph = w - ml - mr, h - mt - mb

    xs_log = [math.log10(p["x"]) for p in pts]
    ys_log = [math.log10(p["y"]) for p in pts]
    x_min = math.floor(min(xs_log) * 2.0) / 2.0 - 0.15
    x_max = math.ceil(max(xs_log) * 2.0) / 2.0 + 0.15
    y_min = math.floor(min(ys_log) * 2.0) / 2.0 - 0.15
    y_max = math.ceil(max(ys_log) * 2.0) / 2.0 + 0.15
    if x_max <= x_min:
        x_max = x_min + 1.0
    if y_max <= y_min:
        y_max = y_min + 1.0

    def sx(v: float) -> float:
        return ml + (math.log10(v) - x_min) / (x_max - x_min) * pw

    def sy(v: float) -> float:
        return mt + ph - (math.log10(v) - y_min) / (y_max - y_min) * ph

    parts: list[str] = [
        f'<svg viewBox="0 0 {w} {h}" class="chart-svg" role="img" aria-label="Compile Time vs Runtime Speed Pareto">',
        '<defs><marker id="traj-arrow" viewBox="0 0 10 10" refX="8" refY="5" markerWidth="6" markerHeight="6" orient="auto-start-reverse">'
        '<path d="M 0 1 L 10 5 L 0 9 z" fill="#94a3b8" opacity="0.75"/></marker></defs>',
        f'<rect x="{ml}" y="{mt}" width="{pw}" height="{ph}" fill="#0f172a" stroke="#1e293b" rx="4"/>',
    ]

    # Grid ticks.
    for deg in range(math.floor(x_min), math.ceil(x_max) + 1):
        val = 10.0**deg
        px = sx(val)
        if ml <= px <= ml + pw:
            parts.append(f'<line x1="{px:.1f}" y1="{mt}" x2="{px:.1f}" y2="{mt+ph}" stroke="#1e293b" stroke-dasharray="3,3"/>')
            parts.append(f'<text x="{px:.1f}" y="{mt+ph+18}" text-anchor="middle" fill="#94a3b8" font-size="11">{val:g} ms</text>')
    for deg in range(math.floor(y_min), math.ceil(y_max) + 1):
        val = 10.0**deg
        py = sy(val)
        if mt <= py <= mt + ph:
            parts.append(f'<line x1="{ml}" y1="{py:.1f}" x2="{ml+pw}" y2="{py:.1f}" stroke="#1e293b" stroke-dasharray="3,3"/>')
            parts.append(f'<text x="{ml-8}" y="{py+4:.1f}" text-anchor="end" fill="#94a3b8" font-size="11">{val:g} ms</text>')

    # Global Pareto frontier across plotted points.
    frontier = stats.pareto_frontier_2d(pts, "x", "y")
    if len(frontier) >= 2:
        f_pts = " ".join(f"{sx(p['x']):.1f},{sy(p['y']):.1f}" for p in frontier)
        parts.append(
            f'<polyline points="{f_pts}" fill="none" stroke="#34d399" stroke-width="2" stroke-dasharray="6,4" opacity="0.85"/>'
        )
    frontier_ids = {(p["machine"], p["cell_id"]) for p in frontier}

    # Profile trajectories: dev -> opt -> max -> verified.
    trajs: dict[tuple[str, str, str, str, str], list[dict[str, Any]]] = defaultdict(list)
    for p in pts:
        trajs[(p["machine"], p["task"], p["lang"], p["backend"], p["track"])].append(p)
    for grp in trajs.values():
        grp.sort(key=lambda p: PROFILE_ORDER.index(p["profile"]) if p["profile"] in PROFILE_ORDER else 99)
        if len(grp) >= 2:
            col = _lang_color(grp[0]["lang"], color_map)
            for a, b in zip(grp[:-1], grp[1:]):
                parts.append(
                    f'<line x1="{sx(a["x"]):.1f}" y1="{sy(a["y"]):.1f}" '
                    f'x2="{sx(b["x"]):.1f}" y2="{sy(b["y"]):.1f}" '
                    f'stroke="{col}" stroke-width="1.6" opacity="0.7" marker-end="url(#traj-arrow)"/>'
                )

    # Points.
    for p in pts:
        col = _lang_color(p["lang"], color_map)
        is_pf = (p["machine"], p["cell_id"]) in frontier_ids
        r = 6.0 if is_pf else 4.5
        stroke = "#f8fafc" if is_pf else "#0f172a"
        tip = (
            f"{p['machine']} | {p['cell_id']}\n"
            f"compile: {p['x']:.2f} ms | runtime: {p['y']:.2f} ms"
            + (" (Pareto)" if is_pf else "")
        )
        parts.append(
            f'<circle cx="{sx(p["x"]):.1f}" cy="{sy(p["y"]):.1f}" r="{r}" fill="{col}" '
            f'stroke="{stroke}" stroke-width="1.5"><title>{_esc(tip)}</title></circle>'
        )
        parts.append(
            f'<text x="{sx(p["x"])+7:.1f}" y="{sy(p["y"])+3:.1f}" fill="#cbd5e1" font-size="9.5">'
            f'{_esc(p["lang"])}:{_esc(p["profile"])}</text>'
        )

    # Axis labels + legend.
    parts.append(f'<text x="{ml + pw / 2:.1f}" y="{h - 10}" text-anchor="middle" fill="#cbd5e1" font-size="12">Cold Compile Time (ms, log scale — lower is better)</text>')
    parts.append(
        f'<text x="18" y="{mt + ph / 2:.1f}" text-anchor="middle" fill="#cbd5e1" font-size="12" '
        f'transform="rotate(-90 18 {mt + ph / 2:.1f})">Runtime Median (ms, log scale — lower is better)</text>'
    )
    ly = mt + 14
    for lang, col in sorted(color_map.items()):
        parts.append(f'<circle cx="{ml + pw + 18}" cy="{ly - 4}" r="4.5" fill="{col}"/>')
        parts.append(f'<text x="{ml + pw + 28}" y="{ly}" fill="#e2e8f0" font-size="11">{_esc(lang)}</text>')
        ly += 18
    parts.append(f'<line x1="{ml+pw+12}" y1="{ly-3}" x2="{ml+pw+24}" y2="{ly-3}" stroke="#34d399" stroke-width="2" stroke-dasharray="4,2"/>')
    parts.append(f'<text x="{ml+pw+28}" y="{ly}" fill="#94a3b8" font-size="10.5">Pareto frontier</text>')
    parts.append("</svg>")
    return "\n".join(parts)


def _render_cross_machine_svg(merged: dict[str, Any]) -> str:
    """Dot-and-whisker normalized ratio SVG comparing cells across machines with arch-shift tags."""
    inv = merged.get("invariance_analysis", [])
    if not inv:
        return '<div class="empty">Need measurements on >= 2 machines to render cross-machine ratio comparison.</div>'

    shown = inv[:20]
    row_h = 28
    ml, mr, mt, mb = 250, 120, 32, 40
    w = 860
    h = mt + mb + len(shown) * row_h
    pw = w - ml - mr

    all_r = [
        v
        for item in shown
        for m in item["by_machine"].values()
        for v in (m["ratio"], m["ratio_ci95"][0], m["ratio_ci95"][1])
        if v is not None and v > 0
    ]
    r_min = min(0.5, min(all_r) * 0.9) if all_r else 0.5
    r_max = max(2.0, max(all_r) * 1.1) if all_r else 2.0

    def sx(v: float) -> float:
        return ml + (v - r_min) / max(r_max - r_min, 1e-6) * pw

    machines = sorted({m for item in shown for m in item["by_machine"]})
    m_colors = {m: PALETTE[i % len(PALETTE)] for i, m in enumerate(machines)}
    badge_colors = {
        "machine-invariant": "#22c55e",
        "arch-sensitive": "#f97316",
        "noise-dominated": "#eab308",
    }

    parts: list[str] = [
        f'<svg viewBox="0 0 {w} {h}" class="chart-svg" role="img" aria-label="Cross-Machine Ratio Comparison">',
        f'<rect x="{ml}" y="{mt}" width="{pw}" height="{len(shown)*row_h}" fill="#0f172a" stroke="#1e293b" rx="4"/>',
        f'<line x1="{sx(1.0):.1f}" y1="{mt}" x2="{sx(1.0):.1f}" y2="{mt+len(shown)*row_h}" stroke="#475569" stroke-dasharray="4,3"/>',
    ]

    # Top machine legend.
    lx = ml
    for m in machines:
        parts.append(f'<circle cx="{lx + 6}" cy="14" r="4.5" fill="{m_colors[m]}"/>')
        parts.append(f'<text x="{lx + 14}" y="18" fill="#e2e8f0" font-size="11">{_esc(m)}</text>')
        lx += 16 + len(m) * 7 + 16

    for idx, item in enumerate(shown):
        cy = mt + idx * row_h + row_h / 2.0
        if idx % 2 == 1:
            parts.append(f'<rect x="{ml}" y="{mt+idx*row_h}" width="{pw}" height="{row_h}" fill="#131c2e" opacity="0.5"/>')
        lbl = f"{item['task']}:{item['lang']}:{item['backend']}:{item['profile']}"
        parts.append(f'<text x="{ml - 8}" y="{cy + 4:.1f}" text-anchor="end" fill="#cbd5e1" font-size="10.5">{_esc(lbl[:36])}</text>')

        m_list = sorted(item["by_machine"].items())
        for mi, (mslug, mdata) in enumerate(m_list):
            offset = (mi - (len(m_list) - 1) / 2.0) * 5.0
            y = cy + offset
            col = m_colors[mslug]
            lo, hi = mdata["ratio_ci95"]
            r = mdata["ratio"]
            parts.append(f'<line x1="{sx(lo):.1f}" y1="{y:.1f}" x2="{sx(hi):.1f}" y2="{y:.1f}" stroke="{col}" stroke-width="2"/>')
            tip = f"{mslug} ({mdata['arch']}): {r:.3f}x [{lo:.3f}, {hi:.3f}]"
            parts.append(f'<circle cx="{sx(r):.1f}" cy="{y:.1f}" r="3.6" fill="{col}"><title>{_esc(tip)}</title></circle>')

        cls = item["classification"]
        bcol = badge_colors.get(cls, "#94a3b8")
        parts.append(
            f'<text x="{ml + pw + 8}" y="{cy + 4:.1f}" fill="{bcol}" font-size="10" font-weight="600">{_esc(cls)}</text>'
        )

    # X axis ticks.
    for i in range(6):
        tv = r_min + (r_max - r_min) * (i / 5.0)
        px = sx(tv)
        parts.append(f'<text x="{px:.1f}" y="{h - 14}" text-anchor="middle" fill="#94a3b8" font-size="10.5">{tv:.2f}x</text>')
    parts.append("</svg>")
    return "\n".join(parts)


def _render_scale_funcs_svg(merged: dict[str, Any], color_map: dict[str, str]) -> str:
    """Log-log SVG scaling curves for scale_funcs (N vs compile ms)."""
    series: list[tuple[str, dict[str, Any]]] = []
    for slug, fits in sorted(merged.get("scale_funcs_by_machine", {}).items()):
        for fkey, fit in sorted(fits.items()):
            if fit.get("points"):
                series.append((f"{slug} | {fkey}", fit))

    if not series:
        return '<div class="empty">No scale_funcs compile scaling data in this merge.</div>'

    w, h = 860, 380
    ml, mr, mt, mb = 72, 230, 24, 50
    pw, ph = w - ml - mr, h - mt - mb

    all_n = [p["scale_n"] for _, f in series for p in f["points"] if p["scale_n"] > 0]
    all_ms = [p["median_ms"] for _, f in series for p in f["points"] if p["median_ms"] > 0]
    if not all_n or not all_ms:
        return '<div class="empty">No positive scale_funcs points.</div>'

    x_min = math.log10(min(all_n)) - 0.1
    x_max = math.log10(max(all_n)) + 0.1
    y_min = math.log10(min(all_ms)) - 0.15
    y_max = math.log10(max(all_ms)) + 0.15
    if x_max <= x_min:
        x_max = x_min + 1.0
    if y_max <= y_min:
        y_max = y_min + 1.0

    def sx(v: float) -> float:
        return ml + (math.log10(v) - x_min) / (x_max - x_min) * pw

    def sy(v: float) -> float:
        return mt + ph - (math.log10(v) - y_min) / (y_max - y_min) * ph

    parts = [
        f'<svg viewBox="0 0 {w} {h}" class="chart-svg" role="img" aria-label="Compile-Stress Scaling">',
        f'<rect x="{ml}" y="{mt}" width="{pw}" height="{ph}" fill="#0f172a" stroke="#1e293b" rx="4"/>',
    ]

    for n_tick in sorted(set(all_n)):
        px = sx(n_tick)
        parts.append(f'<line x1="{px:.1f}" y1="{mt}" x2="{px:.1f}" y2="{mt+ph}" stroke="#1e293b" stroke-dasharray="3,3"/>')
        parts.append(f'<text x="{px:.1f}" y="{mt+ph+18}" text-anchor="middle" fill="#94a3b8" font-size="11">N={n_tick}</text>')
    for deg in range(math.floor(y_min), math.ceil(y_max) + 1):
        val = 10.0**deg
        py = sy(val)
        if mt <= py <= mt + ph:
            parts.append(f'<line x1="{ml}" y1="{py:.1f}" x2="{ml+pw}" y2="{py:.1f}" stroke="#1e293b" stroke-dasharray="3,3"/>')
            parts.append(f'<text x="{ml-8}" y="{py+4:.1f}" text-anchor="end" fill="#94a3b8" font-size="11">{val:g} ms</text>')

    ly = mt + 14
    for idx, (label, fit) in enumerate(series):
        col = _lang_color(fit.get("lang", label), color_map) if idx < len(PALETTE) else PALETTE[idx % len(PALETTE)]
        dash = ' stroke-dasharray="5,3"' if fit.get("phase") != "cold-build" else ""
        pts = [p for p in fit["points"] if p["scale_n"] > 0 and p["median_ms"] > 0]
        poly = " ".join(f"{sx(p['scale_n']):.1f},{sy(p['median_ms']):.1f}" for p in pts)
        parts.append(f'<polyline points="{poly}" fill="none" stroke="{col}" stroke-width="2.2"{dash}/>')
        for p in pts:
            tip = f"{label}\nN={p['scale_n']}: {p['median_ms']:.2f} ms ({p['us_per_func']:.1f} us/unit)"
            parts.append(
                f'<circle cx="{sx(p["scale_n"]):.1f}" cy="{sy(p["median_ms"]):.1f}" r="4" fill="{col}"><title>{_esc(tip)}</title></circle>'
            )
        alpha_s = f"a={fit['alpha']:.2f}" if fit.get("alpha") is not None else "a=—"
        us_s = f"{fit['us_per_func']:.0f}us/unit" if fit.get("us_per_func") is not None else ""
        parts.append(f'<line x1="{ml+pw+10}" y1="{ly-4}" x2="{ml+pw+24}" y2="{ly-4}" stroke="{col}" stroke-width="2.2"{dash}/>')
        parts.append(
            f'<text x="{ml+pw+30}" y="{ly}" fill="#e2e8f0" font-size="10">'
            f'{_esc(fit["lang"])}:{_esc(fit["backend"])} ({_esc(fit["phase"])}) {alpha_s} {us_s}</text>'
        )
        ly += 18

    parts.append(f'<text x="{ml + pw / 2:.1f}" y="{h - 10}" text-anchor="middle" fill="#cbd5e1" font-size="12">Generated Units N (log scale)</text>')
    parts.append(
        f'<text x="18" y="{mt + ph / 2:.1f}" text-anchor="middle" fill="#cbd5e1" font-size="12" '
        f'transform="rotate(-90 18 {mt + ph / 2:.1f})">Compile Wall Time (ms, log scale)</text>'
    )
    parts.append("</svg>")
    return "\n".join(parts)


def render_html_report(merged: dict[str, Any]) -> str:
    """Render self-contained dark-mode HTML dashboard (zero external CDN dependencies)."""
    color_map: dict[str, str] = {}
    pareto_svg = _render_pareto_svg(merged, color_map)
    cross_svg = _render_cross_machine_svg(merged)
    scale_svg = _render_scale_funcs_svg(merged, color_map)

    # 1. Machine Health cards.
    cards_html: list[str] = []
    for m in merged.get("machine_scorecard", []):
        v = m.get("noise_verdict", "NO_DATA")
        v_cls = {"CLEAN": "pill-clean", "MODERATE": "pill-mod", "NOISY": "pill-noisy"}.get(v, "pill-muted")
        pmu_ok = m.get("pmu_hw_ok")
        pmu_lbl = "HW OK" if pmu_ok is True else ("off/blocked" if pmu_ok is False else "n/a")
        preempt_s = (
            f"{float(m['median_preemption_rate']) * 100.0:.1f}%"
            if m.get("median_preemption_rate") is not None
            else "—"
        )
        ghz_cv_s = (
            f"{float(m['median_ghz_cv']) * 100.0:.2f}%"
            if m.get("median_ghz_cv") is not None
            else "—"
        )
        cards_html.append(
            f"""<div class="card">
  <div class="card-head">
    <div><div class="card-title">{_esc(m['slug'])}</div>
    <div class="card-sub">{_esc(m['arch'])} · {_esc(m['env_class'])} · gov: {_esc(m.get('governor') or 'n/a')}</div></div>
    <span class="pill {v_cls}">{_esc(v)}</span>
  </div>
  <div class="metrics-grid">
    <div><span class="m-lbl">A/A Half-Width</span><span class="m-val">{_fmt_num(m.get('aa_half_width_pct'), 2, '%')}</span></div>
    <div><span class="m-lbl">Intra-Block CV</span><span class="m-val">{_fmt_num(m.get('median_intra_cv'), 4)}</span></div>
    <div><span class="m-lbl">Inter-Block CV</span><span class="m-val">{_fmt_num(m.get('median_inter_cv'), 4)}</span></div>
    <div><span class="m-lbl">Env-Pad eta²</span><span class="m-val">{_fmt_num(m.get('median_env_pad_eta2'), 3)}</span></div>
    <div><span class="m-lbl">Drift Spearman</span><span class="m-val">{_fmt_num(m.get('median_drift_spearman'), 3)}</span></div>
    <div><span class="m-lbl">PMU / GHz CV</span><span class="m-val">{_esc(pmu_lbl)} · {ghz_cv_s}</span></div>
    <div><span class="m-lbl">Preempt Rate</span><span class="m-val">{preempt_s}</span></div>
    <div><span class="m-lbl">Campaigns</span><span class="m-val">{m['campaigns']}</span></div>
  </div>
</div>"""
        )

    # 3b. Rank correlation matrix table.
    rm = merged.get("rank_correlation_matrix", {})
    rm_machines = rm.get("machines", [])
    rm_pairs = rm.get("pairs", {})
    rm_rows: list[str] = []
    if len(rm_machines) >= 2:
        hdr_cells = "".join(f"<th>{_esc(m)}</th>" for m in rm_machines)
        body_rows: list[str] = []
        for m1 in rm_machines:
            tds = [f"<td><strong>{_esc(m1)}</strong></td>"]
            for m2 in rm_machines:
                p = rm_pairs.get(m1, {}).get(m2, {})
                rho = _fmt_num(p.get("spearman_rho"), 3)
                tau = _fmt_num(p.get("kendall_tau"), 3)
                sh = p.get("shared_cells", 0)
                tds.append(f"<td>ρ={rho}, τ={tau} <span class='muted'>(n={sh})</span></td>")
            body_rows.append("<tr>" + "".join(tds) + "</tr>")
        rm_rows.append(
            f"<table class='data-table'><thead><tr><th>Machine</th>{hdr_cells}</tr></thead>"
            f"<tbody>{''.join(body_rows)}</tbody></table>"
        )
    else:
        rm_rows.append("<div class='empty'>Single machine shard — rank correlation matrix requires >=2 machines.</div>")

    # 4b. Compile-stress fit summary + Break-even table.
    sf_rows: list[str] = []
    for slug, fits in sorted(merged.get("scale_funcs_by_machine", {}).items()):
        for fkey, fit in sorted(fits.items()):
            task_lbl = fit.get("task") or (fkey.split(":", 1)[0] if fkey.startswith("scale_") else "scale_funcs")
            sf_rows.append(
                f"<tr><td>{_esc(slug)}</td><td>{_esc(task_lbl)}</td><td>{_esc(fit['lang'])}:{_esc(fit['backend'])}</td>"
                f"<td>{_esc(fit['profile'])}</td><td>{_esc(fit['phase'])}</td>"
                f"<td data-sort='{fit.get('alpha') or 0}'>{_fmt_num(fit.get('alpha'), 3)}</td>"
                f"<td data-sort='{fit.get('r2') or 0}'>{_fmt_num(fit.get('r2'), 4)}</td>"
                f"<td data-sort='{fit.get('us_per_func') or 0}'>{_fmt_num(fit.get('us_per_func'), 1)}</td>"
                f"<td data-sort='{fit.get('loc_per_sec') or 0}'>{_fmt_num(fit.get('loc_per_sec'), 0)}</td>"
                f"<td data-sort='{fit.get('bytes_per_func') or 0}'>{_fmt_num(fit.get('bytes_per_func'), 1)}</td></tr>"
            )

    be_rows: list[str] = []
    for b in merged.get("breakeven_table", []):
        be_disp = (
            f"{b['breakeven_runs']:.1f} runs"
            if b["breakeven_runs"] is not None
            else "never"
        )
        be_rows.append(
            f"<tr><td>{_esc(b['machine'])}</td><td>{_esc(b['task'])}</td>"
            f"<td>{_esc(b['lang'])}:{_esc(b['backend'])}</td><td>{_esc(b['track'])}</td>"
            f"<td data-sort='{b['compile_dev_ms']}'>{_fmt_num(b['compile_dev_ms'], 2)} ms</td>"
            f"<td data-sort='{b['compile_max_ms']}'>{_fmt_num(b['compile_max_ms'], 2)} ms</td>"
            f"<td data-sort='{b['run_dev_ms']}'>{_fmt_num(b['run_dev_ms'], 2)} ms</td>"
            f"<td data-sort='{b['run_max_ms']}'>{_fmt_num(b['run_max_ms'], 2)} ms</td>"
            f"<td data-sort='{b['speedup_pct'] or 0}'>{_fmt_num(b['speedup_pct'], 1, '%')}</td>"
            f"<td data-sort='{b['breakeven_runs'] if b['breakeven_runs'] is not None else 1e18}'>{_esc(be_disp)}</td></tr>"
        )

    # 5. Full sortable cell table.
    cell_rows: list[str] = []
    for c in merged.get("cells", []):
        ci = c.get("ci95_ms") or [c["median_ms"], c["median_ms"]]
        pmu = c.get("pmu_medians") or {}
        ins = pmu.get("instructions")
        ins_s = f"{ins / 1e6:.2f}M" if ins is not None else "—"
        ipc_s = _fmt_num(pmu.get("ipc"), 2)
        ratio_s = f"{c['ratio']:.3f}x" if c.get("ratio") is not None else "—"
        b_bytes = c.get("stripped_bytes") or c.get("binary_bytes")
        b_kb = f"{b_bytes / 1024.0:.1f} KiB" if b_bytes else "—"
        gz_s = f"{c['gz_bytes']} B" if c.get("gz_bytes") is not None else "—"
        scale_lbl = f" [N={c['scale_n']}]" if c.get("scale_n") is not None else ""
        cell_rows.append(
            f"<tr>"
            f"<td>{_esc(c['machine'])}</td>"
            f"<td>{_esc(c['task'])}{_esc(scale_lbl)}</td>"
            f"<td>{_esc(c['lang'])}:{_esc(c['backend'])}</td>"
            f"<td>{_esc(c['profile'])}</td>"
            f"<td>{_esc(c['track'])}</td>"
            f"<td>{_esc(c['phase'])}</td>"
            f"<td data-sort='{c['median_ms']}'><code>{_esc(c.get('display_ms') or _fmt_num(c['median_ms'], 3, ' ms'))}</code></td>"
            f"<td data-sort='{ci[1] - ci[0]}'>[{ci[0]:.3f}, {ci[1]:.3f}]</td>"
            f"<td data-sort='{c.get('ratio') if c.get('ratio') is not None else 1e18}'>{ratio_s}</td>"
            f"<td data-sort='{c.get('peak_rss_mb') if c.get('peak_rss_mb') is not None else -1}'>{_fmt_num(c.get('peak_rss_mb'), 2, ' MB')}</td>"
            f"<td data-sort='{b_bytes or -1}'>{b_kb}</td>"
            f"<td data-sort='{c.get('gz_bytes') if c.get('gz_bytes') is not None else -1}'>{gz_s}</td>"
            f"<td data-sort='{ins or -1}'>{ins_s}</td>"
            f"<td data-sort='{pmu.get('ipc') if pmu.get('ipc') is not None else -1}'>{ipc_s}</td>"
            f"</tr>"
        )

    # 6. Hardware Counters & Measurement Ambiguity Diagnostics table.
    sev_bad_flags = {
        "hidden-threads",
        "vm-steal",
        "thermal-throttled",
        "major-faults",
        "preempted",
        "non-deterministic-insns",
    }
    sev_bad_sources = {"vm-steal", "os-preemption-or-io", "non-deterministic-work"}
    amb_rows: list[str] = []
    for c in merged.get("cells", []):
        pmu = c.get("pmu_medians") or {}
        amb = c.get("ambiguity") or {}
        scale_lbl = f" [N={c['scale_n']}]" if c.get("scale_n") is not None else ""

        cyc = pmu.get("cycles")
        if cyc is None:
            cyc_s = "—"
        elif float(cyc) >= 1e9:
            cyc_s = f"{float(cyc) / 1e9:.2f}G"
        else:
            cyc_s = f"{float(cyc) / 1e6:.2f}M"
        ipc_s = _fmt_num(pmu.get("ipc"), 2)
        mpki_s = _fmt_num(pmu.get("cache_mpki"), 2)
        br_s = _fmt_num(pmu.get("branch_miss_rate_pct"), 2, "%")

        ghz = pmu.get("effective_ghz")
        ghz_cv = pmu.get("effective_ghz_cv")
        if ghz is not None and ghz_cv is not None:
            ghz_s = f"{float(ghz):.2f} ({float(ghz_cv) * 100.0:.2f}%)"
        elif ghz is not None:
            ghz_s = f"{float(ghz):.2f}"
        else:
            ghz_s = "—"

        wall_cv = amb.get("wall_cv") if amb.get("wall_cv") is not None else c.get("cv")
        ins_cv = amb.get("ins_cv")
        wcv_s = f"{float(wall_cv) * 100.0:.2f}%" if wall_cv is not None else "—"
        icv_s = f"{float(ins_cv) * 100.0:.2f}%" if ins_cv is not None else "—"
        cv_pair_s = f"{icv_s} / {wcv_s}"

        cpu_wall = amb.get("cpu_wall_ratio")
        cpu_wall_s = f"{float(cpu_wall):.2f}x" if cpu_wall is not None else "—"

        preempt = amb.get("preemption_rate")
        preempt_s = f"{float(preempt) * 100.0:.1f}%" if preempt is not None else "—"

        cov = amb.get("pmu_min_coverage")
        if cov is None:
            cov = pmu.get("pmu_min_coverage")
        cov_s = f"{float(cov) * 100.0:.1f}%" if cov is not None else "—"

        dom = str(amb.get("dominant_source") or "—")
        if dom == "clean":
            dom_cls = "badge-clean"
        elif dom in sev_bad_sources:
            dom_cls = "badge-bad"
        elif dom == "—":
            dom_cls = "badge-muted"
        else:
            dom_cls = "badge-warn"
        dom_html = f'<span class="badge {dom_cls}">{_esc(dom)}</span>'

        flags = amb.get("flags") or []
        if flags:
            flag_html = " ".join(
                f'<span class="badge {"badge-bad" if fl in sev_bad_flags else "badge-warn"}">{_esc(fl)}</span>'
                for fl in flags
            )
        else:
            flag_html = '<span class="badge badge-clean">clean</span>'

        amb_rows.append(
            f"<tr>"
            f"<td>{_esc(c['machine'])}</td>"
            f"<td>{_esc(c['task'])}{_esc(scale_lbl)}</td>"
            f"<td>{_esc(c['lang'])}:{_esc(c['backend'])}</td>"
            f"<td>{_esc(c['profile'])}</td>"
            f"<td>{_esc(c['phase'])}</td>"
            f"<td data-sort='{cyc if cyc is not None else -1}'>{cyc_s}</td>"
            f"<td data-sort='{pmu.get('ipc') if pmu.get('ipc') is not None else -1}'>{ipc_s}</td>"
            f"<td data-sort='{pmu.get('cache_mpki') if pmu.get('cache_mpki') is not None else -1}'>{mpki_s}</td>"
            f"<td data-sort='{pmu.get('branch_miss_rate_pct') if pmu.get('branch_miss_rate_pct') is not None else -1}'>{br_s}</td>"
            f"<td data-sort='{ghz if ghz is not None else -1}'>{ghz_s}</td>"
            f"<td data-sort='{wall_cv if wall_cv is not None else -1}'><code>{cv_pair_s}</code></td>"
            f"<td data-sort='{cpu_wall if cpu_wall is not None else -1}'>{cpu_wall_s}</td>"
            f"<td data-sort='{preempt if preempt is not None else -1}'>{preempt_s}</td>"
            f"<td data-sort='{cov if cov is not None else -1}'>{cov_s}</td>"
            f"<td>{dom_html}</td>"
            f"<td data-sort='{len(flags)}'>{flag_html}</td>"
            f"</tr>"
        )

    return f"""<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="utf-8"/>
<meta name="viewport" content="width=device-width, initial-scale=1"/>
<title>Cross-Compiler Benchmark Suite Report</title>
<style>
:root {{
  --bg: #0b0f17; --panel: #131926; --panel-2: #0f172a; --border: #1e293b;
  --text: #e2e8f0; --muted: #94a3b8; --accent: #60a5fa;
  --clean: #22c55e; --mod: #eab308; --noisy: #ef4444;
}}
* {{ box-sizing: border-box; }}
body {{
  margin: 0; padding: 24px 28px 64px; background: var(--bg); color: var(--text);
  font-family: ui-sans-serif, system-ui, -apple-system, Segoe UI, Roboto, sans-serif;
  line-height: 1.45;
}}
h1 {{ margin: 0 0 4px; font-size: 1.65rem; font-weight: 700; }}
h2 {{ margin: 28px 0 12px; font-size: 1.15rem; font-weight: 600; color: #f1f5f9; border-bottom: 1px solid var(--border); padding-bottom: 6px; }}
.sub {{ color: var(--muted); font-size: 0.9rem; margin-bottom: 20px; }}
.cards {{ display: grid; grid-template-columns: repeat(auto-fill, minmax(300px, 1fr)); gap: 14px; }}
.card {{ background: var(--panel); border: 1px solid var(--border); border-radius: 10px; padding: 14px 16px; }}
.card-head {{ display: flex; justify-content: space-between; align-items: flex-start; gap: 10px; margin-bottom: 12px; }}
.card-title {{ font-weight: 700; font-size: 1rem; }}
.card-sub {{ color: var(--muted); font-size: 0.8rem; margin-top: 2px; }}
.metrics-grid {{ display: grid; grid-template-columns: repeat(3, 1fr); gap: 10px; }}
.m-lbl {{ display: block; font-size: 0.72rem; color: var(--muted); text-transform: uppercase; letter-spacing: 0.03em; }}
.m-val {{ display: block; font-size: 0.95rem; font-weight: 600; font-variant-numeric: tabular-nums; margin-top: 2px; }}
.pill {{ padding: 2px 9px; border-radius: 999px; font-size: 0.72rem; font-weight: 700; letter-spacing: 0.04em; }}
.pill-clean {{ background: rgba(34,197,94,0.16); color: var(--clean); border: 1px solid rgba(34,197,94,0.35); }}
.pill-mod {{ background: rgba(234,179,8,0.16); color: var(--mod); border: 1px solid rgba(234,179,8,0.35); }}
.pill-noisy {{ background: rgba(239,68,68,0.16); color: var(--noisy); border: 1px solid rgba(239,68,68,0.35); }}
.pill-muted {{ background: rgba(148,163,184,0.15); color: var(--muted); border: 1px solid var(--border); }}
.badge {{ display: inline-block; padding: 1px 7px; border-radius: 5px; font-size: 0.72rem; font-weight: 600; margin-right: 4px; }}
.badge-clean {{ background: rgba(34,197,94,0.15); color: var(--clean); border: 1px solid rgba(34,197,94,0.35); }}
.badge-warn {{ background: rgba(234,179,8,0.15); color: var(--mod); border: 1px solid rgba(234,179,8,0.35); }}
.badge-bad {{ background: rgba(239,68,68,0.15); color: var(--noisy); border: 1px solid rgba(239,68,68,0.35); }}
.badge-muted {{ background: rgba(148,163,184,0.14); color: var(--muted); border: 1px solid var(--border); }}
.panel {{ background: var(--panel); border: 1px solid var(--border); border-radius: 10px; padding: 16px; margin-top: 12px; overflow-x: auto; }}
.chart-svg {{ width: 100%; max-width: 920px; height: auto; display: block; }}
.empty {{ color: var(--muted); font-style: italic; padding: 12px 4px; }}
.muted {{ color: var(--muted); font-size: 0.8rem; }}
.filter-bar {{ display: flex; gap: 10px; align-items: center; margin-bottom: 10px; }}
.filter-bar input {{
  background: var(--panel-2); color: var(--text); border: 1px solid var(--border);
  border-radius: 6px; padding: 6px 10px; font-size: 0.88rem; min-width: 280px;
}}
table.data-table {{ width: 100%; border-collapse: collapse; font-size: 0.84rem; font-variant-numeric: tabular-nums; }}
table.data-table th, table.data-table td {{ padding: 7px 9px; border-bottom: 1px solid var(--border); text-align: left; white-space: nowrap; }}
table.data-table th {{ color: var(--muted); font-weight: 600; cursor: pointer; user-select: none; position: sticky; top: 0; background: var(--panel); }}
table.data-table th:hover {{ color: var(--text); }}
table.data-table tr:hover td {{ background: rgba(96,165,250,0.06); }}
code {{ font-family: ui-monospace, SFMono-Regular, Menlo, Consolas, monospace; font-size: 0.83rem; }}
</style>
</head>
<body>
<h1>Cross-Compiler Benchmark Suite Report</h1>
<div class="sub">Generated {_esc(merged['generated_at'])} · {merged['n_machines']} machine(s) · {merged['n_campaigns']} campaign(s) · {len(merged.get('cells', []))} cell slices</div>

<h2>1. Machine Health &amp; Noise Dynamics</h2>
<div class="cards">{''.join(cards_html) or '<div class="empty">No machine shards found.</div>'}</div>

<h2>2. Compile Time vs. Runtime Speed Pareto (Profile Trajectories)</h2>
<div class="panel">{pareto_svg}</div>

<h2>3. Cross-Machine Normalized Speed Ratios &amp; Rank Correlation</h2>
<div class="panel">{cross_svg}</div>
<div class="panel">{''.join(rm_rows)}</div>

<h2>4. Compile-Stress Scaling Curves &amp; Optimization Break-Even</h2>
<div class="panel">{scale_svg}</div>
<div class="panel">
  <table class="data-table sortable">
    <thead><tr><th>Machine</th><th>Task</th><th>Compiler</th><th>Profile</th><th>Phase</th><th>Alpha</th><th>R²</th><th>µs/unit</th><th>LOC/s</th><th>Bytes/unit</th></tr></thead>
    <tbody>{''.join(sf_rows) or '<tr><td colspan="10" class="empty">No compile-stress fits recorded.</td></tr>'}</tbody>
  </table>
</div>
<div class="panel">
  <table class="data-table sortable">
    <thead><tr><th>Machine</th><th>Task</th><th>Compiler</th><th>Track</th><th>Compile dev</th><th>Compile max</th><th>Run dev</th><th>Run max</th><th>Speedup</th><th>Break-even</th></tr></thead>
    <tbody>{''.join(be_rows) or '<tr><td colspan="10" class="empty">No dev-vs-max break-even pairs recorded.</td></tr>'}</tbody>
  </table>
</div>

<h2>5. All Measured Cells (Noise-Masked Medians &amp; Hardware Telemetry)</h2>
<div class="panel">
  <div class="filter-bar">
    <input id="cell-filter" type="search" placeholder="Filter by machine, task, lang, profile, phase..."/>
    <span id="cell-count" class="muted"></span>
  </div>
  <table id="cells-table" class="data-table sortable">
    <thead>
      <tr>
        <th>Machine</th><th>Task</th><th>Compiler</th><th>Profile</th><th>Track</th><th>Phase</th>
        <th>Median (masked)</th><th>95% CI (ms)</th><th>Ratio</th><th>Peak RSS</th>
        <th>Binary</th><th>Gzip Src</th><th>PMU Insns</th><th>IPC</th>
      </tr>
    </thead>
    <tbody>{''.join(cell_rows) or '<tr><td colspan="14" class="empty">No cells measured.</td></tr>'}</tbody>
  </table>
</div>

<h2>6. Hardware Counters &amp; Measurement Ambiguity Diagnostics</h2>
<div class="panel">
  <div class="filter-bar">
    <input id="amb-filter" type="search" placeholder="Filter by machine, task, dominant source, flag..."/>
    <span id="amb-count" class="muted"></span>
  </div>
  <table id="amb-table" class="data-table sortable">
    <thead>
      <tr>
        <th>Machine</th><th>Task</th><th>Compiler</th><th>Profile</th><th>Phase</th>
        <th>Cycles</th><th>IPC</th><th>Cache MPKI</th><th>Branch Miss %</th>
        <th>Eff. GHz (CV)</th><th>Insns CV vs Wall CV</th><th>CPU/Wall</th>
        <th>Preempt %</th><th>PMU Cov</th><th>Dominant Source</th><th>Flags</th>
      </tr>
    </thead>
    <tbody>{''.join(amb_rows) or '<tr><td colspan="16" class="empty">No ambiguity diagnostics available.</td></tr>'}</tbody>
  </table>
</div>

<script>
(function() {{
  function cellVal(td) {{
    const ds = td.getAttribute('data-sort');
    if (ds !== null) {{
      const num = parseFloat(ds);
      if (!Number.isNaN(num)) return num;
    }}
    return td.textContent.trim().toLowerCase();
  }}
  document.querySelectorAll('table.sortable').forEach(tbl => {{
    const headers = tbl.querySelectorAll('thead th');
    headers.forEach((th, idx) => {{
      let asc = true;
      th.addEventListener('click', () => {{
        const tbody = tbl.querySelector('tbody');
        const rows = Array.from(tbody.querySelectorAll('tr'));
        rows.sort((a, b) => {{
          const va = cellVal(a.children[idx]);
          const vb = cellVal(b.children[idx]);
          if (typeof va === 'number' && typeof vb === 'number') return asc ? va - vb : vb - va;
          return asc ? String(va).localeCompare(String(vb)) : String(vb).localeCompare(String(va));
        }});
        asc = !asc;
        rows.forEach(r => tbody.appendChild(r));
      }});
    }});
  }});
  function wireFilter(inputId, tableId, countId) {{
    const inp = document.getElementById(inputId);
    const tbl = document.getElementById(tableId);
    const cnt = document.getElementById(countId);
    if (!inp || !tbl) return;
    const rows = Array.from(tbl.querySelectorAll('tbody tr'));
    function update() {{
      const q = inp.value.trim().toLowerCase();
      let shown = 0;
      rows.forEach(r => {{
        const ok = !q || r.textContent.toLowerCase().includes(q);
        r.style.display = ok ? '' : 'none';
        if (ok) shown++;
      }});
      if (cnt) cnt.textContent = shown + ' / ' + rows.length + ' rows';
    }}
    inp.addEventListener('input', update);
    update();
  }}
  wireFilter('cell-filter', 'cells-table', 'cell-count');
  wireFilter('amb-filter', 'amb-table', 'amb-count');
}})();
</script>
</body>
</html>
"""


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description="Merge multi-machine benchmark shards and generate HTML report.")
    ap.add_argument("--runs-dir", type=Path, default=schema.RUNS_DIR)
    ap.add_argument("--out-dir", type=Path, default=schema.RUNS_DIR / "merged")
    ap.add_argument("--export-status-json", type=Path, default=None)
    ap.add_argument("--export-status-native", type=Path, default=None)
    ap.add_argument("--export-status-suite", type=Path, default=None)
    ap.add_argument(
        "--check-upgrade",
        nargs=2,
        metavar=("INCOMING_JSON", "CURRENT_JSON"),
        type=Path,
        default=None,
        help="Validate INCOMING_JSON does not downgrade CURRENT_JSON (exits 0 if ok, 1 otherwise)",
    )
    ap.add_argument("--native-machine", default=None, help="Machine slug for --export-status-native")
    ap.add_argument("--native-c-profile", default="opt", help="C profile for --export-status-native (default: opt)")
    ap.add_argument("--bootstrap-iters", type=int, default=2000)
    ap.add_argument("--force-recompute", action="store_true")
    args = ap.parse_args(argv)

    if args.check_upgrade is not None:
        inc_p, cur_p = args.check_upgrade
        inc = json.loads(inc_p.read_text(encoding="utf-8"))
        cur = json.loads(cur_p.read_text(encoding="utf-8"))
        ok, reasons = check_suite_upgrade(inc, cur)
        if not ok:
            print("upgrade rejected: " + "; ".join(reasons), file=sys.stderr)
            return 1
        print("upgrade accepted")
        return 0

    merged = aggregate_runs(
        args.runs_dir,
        args.out_dir,
        force_recompute=args.force_recompute,
        bootstrap_iters=args.bootstrap_iters,
        export_status_json=args.export_status_json,
        export_status_native=args.export_status_native,
        export_status_suite=args.export_status_suite,
        native_machine=args.native_machine,
        native_c_profile=args.native_c_profile,
    )
    print(
        f"Aggregated {merged['n_campaigns']} campaign(s) across {merged['n_machines']} machine(s) "
        f"-> {args.out_dir / 'merged.json'} & {args.out_dir / 'report.html'}"
    )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
