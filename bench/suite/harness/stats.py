#!/usr/bin/env python
"""Pure-stdlib rigorous statistics, noise decomposition, and JIT changepoint analysis."""

from __future__ import annotations

import argparse
from collections import defaultdict
import json
import math
from pathlib import Path
import random
import statistics
import sys
from typing import Any

if __package__ in (None, ""):
    _HARNESS_DIR = Path(__file__).resolve().parent
    if str(_HARNESS_DIR) not in sys.path:
        sys.path.insert(0, str(_HARNESS_DIR))
    import schema  # type: ignore[import-not-found]
else:
    from . import schema

DEFAULT_BASELINE_PREF: tuple[str, ...] = ("c:gcc:opt", "c:gcc:max", "rust:rustc:opt")


def _median(vals: list[float]) -> float:
    n = len(vals)
    if n == 0:
        return 0.0
    s = sorted(vals)
    mid = n // 2
    if n % 2 == 1:
        return s[mid]
    return 0.5 * (s[mid - 1] + s[mid])


def _percentile(ordered: list[float], fraction: float) -> float:
    n = len(ordered)
    if n == 0:
        return 0.0
    if n == 1:
        return ordered[0]
    pos = fraction * (n - 1)
    lo = int(math.floor(pos))
    hi = int(math.ceil(pos))
    if lo == hi:
        return ordered[lo]
    w = pos - lo
    return ordered[lo] * (1.0 - w) + ordered[hi] * w


def _sample_cv(vals: list[float]) -> float:
    if len(vals) < 2:
        return 0.0
    mean = sum(vals) / len(vals)
    if mean == 0.0:
        return 0.0
    var = sum((x - mean) ** 2 for x in vals) / (len(vals) - 1)
    return math.sqrt(max(var, 0.0)) / abs(mean)


def _rank_values(vals: list[float]) -> list[float]:
    """Average-tie ranks (1-based)."""
    n = len(vals)
    indexed = sorted(enumerate(vals), key=lambda kv: kv[1])
    ranks = [0.0] * n
    i = 0
    while i < n:
        j = i
        while j + 1 < n and indexed[j + 1][1] == indexed[i][1]:
            j += 1
        avg_rank = 0.5 * (i + j) + 1.0
        for k in range(i, j + 1):
            ranks[indexed[k][0]] = avg_rank
        i = j + 1
    return ranks


def spearman_corr(xs: list[float], ys: list[float]) -> float | None:
    """Exact Spearman rank correlation with average tie handling."""
    n = len(xs)
    if n < 3 or n != len(ys):
        return None
    rx = _rank_values(xs)
    ry = _rank_values(ys)
    mx = sum(rx) / n
    my = sum(ry) / n
    num = sum((a - mx) * (b - my) for a, b in zip(rx, ry))
    dx = sum((a - mx) ** 2 for a in rx)
    dy = sum((b - my) ** 2 for b in ry)
    denom = math.sqrt(dx * dy)
    if denom == 0.0:
        return 0.0
    return max(-1.0, min(1.0, num / denom))


def kendall_tau_b(xs: list[float], ys: list[float]) -> float | None:
    """Exact Kendall tau-b rank correlation handling ties."""
    n = len(xs)
    if n < 2 or n != len(ys):
        return None
    concordant = 0
    discordant = 0
    ties_x = 0
    ties_y = 0
    for i in range(n):
        for j in range(i + 1, n):
            dx = xs[i] - xs[j]
            dy = ys[i] - ys[j]
            if dx == 0.0 and dy == 0.0:
                continue
            if dx == 0.0:
                ties_x += 1
            elif dy == 0.0:
                ties_y += 1
            elif (dx > 0.0 and dy > 0.0) or (dx < 0.0 and dy < 0.0):
                concordant += 1
            else:
                discordant += 1
    denom = math.sqrt((concordant + discordant + ties_x) * (concordant + discordant + ties_y))
    if denom == 0.0:
        return 0.0
    return max(-1.0, min(1.0, (concordant - discordant) / denom))


def hierarchical_bootstrap_ci(
    blocks: dict[Any, list[float]],
    bootstrap_iters: int = 2000,
    seed: int = 1,
) -> tuple[list[float], list[float]]:
    """Multilevel bootstrap (Kalibera & Jones): resample blocks, then within each block.

    Returns (ci95=[lo, hi], bootstrap_medians).
    """
    non_empty = [vals for _, vals in sorted(blocks.items(), key=lambda kv: str(kv[0])) if vals]
    all_vals = [v for grp in non_empty for v in grp]
    if not all_vals:
        return [0.0, 0.0], []
    if len(all_vals) == 1:
        v = all_vals[0]
        return [v, v], [v] * bootstrap_iters

    rng = random.Random(seed)
    n_blocks = len(non_empty)
    boot_meds: list[float] = []
    for _ in range(bootstrap_iters):
        sample: list[float] = []
        for _ in range(n_blocks):
            grp = non_empty[rng.randrange(n_blocks)]
            k = len(grp)
            for _ in range(k):
                sample.append(grp[rng.randrange(k)])
        boot_meds.append(_median(sample))
    ordered = sorted(boot_meds)
    return [_percentile(ordered, 0.025), _percentile(ordered, 0.975)], boot_meds


def paired_ratio_bootstrap(
    target_blocks: dict[Any, dict[Any, list[float]]],
    base_blocks: dict[Any, dict[Any, list[float]]],
    bootstrap_iters: int = 2000,
    seed: int = 1,
) -> tuple[float | None, list[float] | None, list[float]]:
    """Block-matched paired ratio bootstrap (median(target) / median(baseline)).

    Input maps block -> round -> list[wall_ms]. Preserves block and round pairing
    whenever both cells ran in the same block/round.
    """
    t_all = [v for rounds in target_blocks.values() for vs in rounds.values() for v in vs]
    b_all = [v for rounds in base_blocks.values() for vs in rounds.values() for v in vs]
    if not t_all or not b_all:
        return None, None, []
    t_med = _median(t_all)
    b_med = _median(b_all)
    if b_med <= 0.0:
        return None, None, []
    point_ratio = t_med / b_med

    rng = random.Random(seed)
    common_blocks = sorted(set(target_blocks.keys()) & set(base_blocks.keys()), key=str)
    boot_ratios: list[float] = []

    if common_blocks:
        # Precompute per-block paired or unpaired structures for speed.
        block_pairs: list[tuple[bool, list[tuple[float, float]] | tuple[list[float], list[float]]]] = []
        for blk in common_blocks:
            t_rounds = target_blocks[blk]
            b_rounds = base_blocks[blk]
            common_rounds = sorted(set(t_rounds.keys()) & set(b_rounds.keys()), key=str)
            pairs: list[tuple[float, float]] = []
            for rnd in common_rounds:
                tv = t_rounds[rnd]
                bv = b_rounds[rnd]
                for x, y in zip(tv, bv):
                    pairs.append((x, y))
            if pairs:
                block_pairs.append((True, pairs))
            else:
                tv_flat = [v for vs in t_rounds.values() for v in vs]
                bv_flat = [v for vs in b_rounds.values() for v in vs]
                if tv_flat and bv_flat:
                    block_pairs.append((False, (tv_flat, bv_flat)))
        if block_pairs:
            nb = len(block_pairs)
            for _ in range(bootstrap_iters):
                ts: list[float] = []
                bs: list[float] = []
                for _ in range(nb):
                    is_paired, payload = block_pairs[rng.randrange(nb)]
                    if is_paired:
                        pairs = payload  # type: ignore[assignment]
                        k = len(pairs)
                        for _ in range(k):
                            x, y = pairs[rng.randrange(k)]
                            ts.append(x)
                            bs.append(y)
                    else:
                        tv_flat, bv_flat = payload  # type: ignore[misc]
                        kt, kb = len(tv_flat), len(bv_flat)
                        for _ in range(kt):
                            ts.append(tv_flat[rng.randrange(kt)])
                        for _ in range(kb):
                            bs.append(bv_flat[rng.randrange(kb)])
                bm = _median(bs)
                if bm > 0.0:
                    boot_ratios.append(_median(ts) / bm)
    else:
        # Fallback: independent hierarchical bootstrap when no shared blocks exist.
        t_flat_blocks = {b: [v for vs in r.values() for v in vs] for b, r in target_blocks.items()}
        b_flat_blocks = {b: [v for vs in r.values() for v in vs] for b, r in base_blocks.items()}
        _, t_boots = hierarchical_bootstrap_ci(t_flat_blocks, bootstrap_iters=bootstrap_iters, seed=seed)
        _, b_boots = hierarchical_bootstrap_ci(b_flat_blocks, bootstrap_iters=bootstrap_iters, seed=seed + 17)
        for tm, bm in zip(t_boots, b_boots):
            if bm > 0.0:
                boot_ratios.append(tm / bm)

    if not boot_ratios:
        return point_ratio, [point_ratio, point_ratio], []
    ordered = sorted(boot_ratios)
    ci95 = [_percentile(ordered, 0.025), _percentile(ordered, 0.975)]
    return point_ratio, ci95, boot_ratios


def format_masked(median: float, ci_lo: float, ci_hi: float, unit: str = "ms") -> str:
    """Temci-style noise-masked display: parenthesize digits inside the CI half-width.

    Example: median=14.238, ci=[14.20, 14.28] -> half-width=0.042 (10^-2 place)
    -> '14.2(38) ms'.
    """
    suffix = f" {unit}" if unit else ""
    if not (math.isfinite(median) and math.isfinite(ci_lo) and math.isfinite(ci_hi)):
        return f"{median}{suffix}"
    hw = max(abs(median - ci_lo), abs(ci_hi - median))
    if hw <= 0.0:
        return f"{median:.3f}{suffix}" if abs(median) < 1000.0 else f"{median:.1f}{suffix}"

    sign = "-" if median < 0 else ""
    val = abs(median)
    p = math.floor(math.log10(hw))

    if p < 0:
        # Show 2 digits starting at the uncertainty position 10^p.
        dec = min(max(-p + 1, 1), 6)
        s = f"{val:.{dec}f}"
        int_part, frac_part = s.split(".")
        stable_frac = -p - 1  # number of fractional digits strictly above 10^p
        if stable_frac >= len(frac_part):
            return f"{sign}{s}{suffix}"
        if stable_frac > 0:
            stable = f"{int_part}.{frac_part[:stable_frac]}"
            noisy = frac_part[stable_frac:]
            return f"{sign}{stable}({noisy}){suffix}"
        # p == -1: uncertainty starts at the tenths digit.
        return f"{sign}{int_part}.({frac_part}){suffix}"

    # p >= 0: uncertainty starts in the integer part (10^p).
    if p == 0:
        s = f"{val:.1f}"
        int_part, frac_part = s.split(".")
        if len(int_part) <= 1:
            return f"{sign}({int_part}.{frac_part}){suffix}"
        return f"{sign}{int_part[:-1]}({int_part[-1]}.{frac_part}){suffix}"

    s_int = f"{val:.0f}"
    noisy_digits = p + 1
    if len(s_int) <= noisy_digits:
        return f"{sign}({s_int}){suffix}"
    split = len(s_int) - noisy_digits
    return f"{sign}{s_int[:split]}({s_int[split:]}){suffix}"


def compute_env_pad_eta2(rows: list[dict[str, Any]]) -> float | None:
    """One-way ANOVA eta^2 explaining wall_ns variance by env_pad_bytes (Mytkowicz sensitivity)."""
    groups: dict[int, list[float]] = defaultdict(list)
    all_vals: list[float] = []
    for r in rows:
        pad = r.get("env_pad_bytes")
        val = r.get("wall_ns")
        if pad is None or val is None:
            continue
        fv = float(val)
        groups[int(pad)].append(fv)
        all_vals.append(fv)
    # Require at least two env_pad groups with >= 2 replicates each so within-group variance is defined.
    if len(groups) < 2 or sum(1 for g in groups.values() if len(g) >= 2) < 2:
        return None
    grand_mean = sum(all_vals) / len(all_vals)
    ss_total = sum((v - grand_mean) ** 2 for v in all_vals)
    if ss_total <= 0.0:
        return 0.0
    ss_between = 0.0
    for grp in groups.values():
        g_mean = sum(grp) / len(grp)
        ss_between += len(grp) * ((g_mean - grand_mean) ** 2)
    return max(0.0, min(1.0, ss_between / ss_total))


def compute_noise_decomposition(rows: list[dict[str, Any]]) -> dict[str, float | None]:
    """Decompose jitter into intra-block CV, inter-block CV, env-pad eta^2, and drift Spearman."""
    ordered = sorted(
        rows,
        key=lambda r: (
            int(r.get("block", 0)),
            int(r.get("round", 0)),
            int(r.get("order_in_round", 0)),
        ),
    )

    # Intra-block CV: median CV within each (block, env_pad_bytes) group.
    intra_groups: dict[tuple[int, int], list[float]] = defaultdict(list)
    by_block: dict[int, list[float]] = defaultdict(list)
    for r in ordered:
        ms = float(r["wall_ns"]) / 1e6
        blk = int(r.get("block", 0))
        pad = int(r.get("env_pad_bytes", 0) or 0)
        intra_groups[(blk, pad)].append(ms)
        by_block[blk].append(ms)

    intra_cvs = [_sample_cv(vs) for vs in intra_groups.values() if len(vs) >= 2]
    if not intra_cvs:
        intra_cvs = [_sample_cv(vs) for vs in by_block.values() if len(vs) >= 2]
    intra_block_cv = _median(intra_cvs) if intra_cvs else None

    block_medians = [_median(vs) for _, vs in sorted(by_block.items()) if vs]
    inter_block_cv = _sample_cv(block_medians) if len(block_medians) >= 2 else None

    env_pad_eta2 = compute_env_pad_eta2(ordered)

    xs = [float(i) for i in range(len(ordered))]
    ys = [float(r["wall_ns"]) for r in ordered]
    drift = spearman_corr(xs, ys)

    return {
        "intra_block_cv": round(intra_block_cv, 6) if intra_block_cv is not None else None,
        "inter_block_cv": round(inter_block_cv, 6) if inter_block_cv is not None else None,
        "env_pad_eta2": round(env_pad_eta2, 6) if env_pad_eta2 is not None else None,
        "drift_spearman": round(drift, 6) if drift is not None else None,
    }


def detect_changepoints_log(
    iter_ns: list[float],
    min_seg_len: int = 4,
    penalty_scale: float = 3.0,
) -> list[int]:
    """PELT-pruned exact optimal segmentation on log(iter_ns) with BIC penalty.

    Returns sorted internal changepoint indices (start index of each segment after segment 0).
    """
    n = len(iter_ns)
    if n < 2 * min_seg_len:
        return []
    y = [math.log(max(float(v), 1.0)) for v in iter_ns]

    # Robust noise scale from MAD of first differences (Rice/Hall estimator)
    # so large warmup shifts do not inflate sigma.
    diffs = [abs(y[i] - y[i - 1]) for i in range(1, n)]
    mad_diff = _median(diffs)
    sigma = mad_diff / (math.sqrt(2.0) * 0.67448975)
    sigma = max(sigma, 0.015)
    sigma2 = sigma * sigma

    # Prefix sums for O(1) segment SSE.
    s1 = [0.0] * (n + 1)
    s2 = [0.0] * (n + 1)
    for i, val in enumerate(y):
        s1[i + 1] = s1[i] + val
        s2[i + 1] = s2[i] + val * val

    def seg_cost(a: int, b: int) -> float:
        length = b - a
        d1 = s1[b] - s1[a]
        d2 = s2[b] - s2[a]
        sse = max(0.0, d2 - (d1 * d1) / length)
        return sse / sigma2

    # BIC-like penalty scaled by log(n) (plus small constant for short series).
    beta = penalty_scale * math.log(max(n, 2)) + 2.0

    best_cost = [math.inf] * (n + 1)
    best_prev = [-1] * (n + 1)
    best_cost[0] = -beta

    candidates: list[int] = [0]
    for t in range(min_seg_len, n + 1):
        # Add newly eligible changepoint position.
        new_cand = t - min_seg_len
        if new_cand >= min_seg_len and best_cost[new_cand] < math.inf:
            candidates.append(new_cand)

        best_c = math.inf
        best_s = 0
        for s in candidates:
            if t - s < min_seg_len:
                continue
            c = best_cost[s] + seg_cost(s, t) + beta
            if c < best_c:
                best_c = c
                best_s = s
        best_cost[t] = best_c
        best_prev[t] = best_s

        # Exact PELT pruning: prune s if best_cost[s] + seg_cost(s, t) >= best_cost[t]
        # (since adding future data can only increase SSE >= 0).
        if best_c < math.inf:
            next_cands: list[int] = []
            for s in candidates:
                if t - s < min_seg_len:
                    next_cands.append(s)
                elif best_cost[s] + seg_cost(s, t) <= best_c + 1e-9:
                    next_cands.append(s)
            candidates = next_cands

    # Backtrack changepoints.
    cps: list[int] = []
    cur = n
    while cur > 0:
        prev = best_prev[cur]
        if prev <= 0:
            break
        cps.append(prev)
        cur = prev
    cps.reverse()

    # Post-filter negligible shifts (< max(2.5*sigma, 0.04) in log space) to prevent false splits.
    min_log_jump = max(2.5 * sigma, 0.04)
    bounds = [0] + cps + [n]
    changed = True
    while changed and len(bounds) > 2:
        changed = False
        for i in range(1, len(bounds) - 1):
            a, b, c = bounds[i - 1], bounds[i], bounds[i + 1]
            m1 = (s1[b] - s1[a]) / (b - a)
            m2 = (s1[c] - s1[b]) / (c - b)
            if abs(m2 - m1) < min_log_jump:
                bounds.pop(i)
                changed = True
                break
    return bounds[1:-1]


def analyze_jit_warmup(
    iter_ns_by_invocation: dict[Any, list[float]] | list[list[float]],
    min_seg_len: int = 4,
    penalty_scale: float = 3.0,
    bootstrap_iters: int = 2000,
) -> dict[str, Any]:
    """Classify JIT invocations into steady-state / slowdown / no-steady-state.

    Accepts either {invocation_id: [iter_ns, ...]} or [[iter_ns, ...], ...].
    Reports per-invocation changepoints and pooled post-changepoint steady-state median + CI.
    """
    if isinstance(iter_ns_by_invocation, list):
        inv_map: dict[Any, list[float]] = {i: seq for i, seq in enumerate(iter_ns_by_invocation)}
    else:
        inv_map = iter_ns_by_invocation

    inv_reports: list[dict[str, Any]] = []
    counts = {"steady-state": 0, "slowdown": 0, "no-steady-state": 0}
    steady_blocks: dict[Any, list[float]] = {}

    for inv_id, seq in sorted(inv_map.items(), key=lambda kv: str(kv[0])):
        n = len(seq)
        if n == 0:
            continue
        cps = detect_changepoints_log(seq, min_seg_len=min_seg_len, penalty_scale=penalty_scale)
        bounds = [0] + cps + [n]
        segments: list[dict[str, Any]] = []
        for a, b in zip(bounds[:-1], bounds[1:]):
            seg_ms = [float(v) / 1e6 for v in seq[a:b]]
            segments.append(
                {
                    "start": a,
                    "end": b,
                    "length": b - a,
                    "median_ms": round(_median(seg_ms), 6),
                    "cv": round(_sample_cv(seg_ms), 6),
                }
            )

        last_seg = segments[-1]
        tail_start = last_seg["start"]
        tail_ms = [float(v) / 1e6 for v in seq[tail_start:]]
        tail_cv = _sample_cv(tail_ms)
        tail_drift = spearman_corr([float(i) for i in range(len(tail_ms))], tail_ms)
        tail_rel_change = 0.0
        if len(tail_ms) >= 4:
            q = max(2, len(tail_ms) // 4)
            head_m = _median(tail_ms[:q])
            end_m = _median(tail_ms[-q:])
            if head_m > 0.0:
                tail_rel_change = abs(end_m - head_m) / head_m

        # Detect slowdown: any earlier segment (not just initial warmup) that is
        # meaningfully faster than the final segment (e.g., JIT deopt / GC regression).
        earlier_fast_ms: float | None = None
        if len(segments) >= 2:
            # Consider any segment before the last one.
            min_earlier = min(s["median_ms"] for s in segments[:-1])
            if min_earlier > 0.0 and last_seg["median_ms"] > min_earlier * 1.12:
                earlier_fast_ms = min_earlier

        # Detect no-steady-state: continuous monotonic drift, very high tail CV,
        # or incessant late changepoints leaving an unsettled tail.
        unsettled_drift = (
            tail_drift is not None and abs(tail_drift) >= 0.65 and tail_rel_change >= 0.10
        )
        unsettled_cv = tail_cv >= 0.25
        unsettled_tail_short = len(segments) >= 4 and last_seg["length"] < max(min_seg_len + 1, int(0.30 * n))
        # Also catch repeated late changepoints in the second half of the trace.
        late_cps = [c for c in cps if c >= n // 2]
        unsettled_late_churn = len(late_cps) >= 2 and last_seg["length"] < int(0.30 * n)

        if unsettled_cv or unsettled_drift or unsettled_tail_short or unsettled_late_churn:
            classification = "no-steady-state"
        elif earlier_fast_ms is not None:
            classification = "slowdown"
        else:
            classification = "steady-state"

        counts[classification] += 1
        tail_ci, _ = hierarchical_bootstrap_ci({inv_id: tail_ms}, bootstrap_iters=min(bootstrap_iters, 1000), seed=1)
        if classification == "steady-state":
            steady_blocks[inv_id] = tail_ms

        inv_reports.append(
            {
                "invocation": inv_id,
                "n_iters": n,
                "classification": classification,
                "changepoints": cps,
                "steady_start_iter": tail_start,
                "steady_median_ms": round(_median(tail_ms), 6),
                "steady_ci95_ms": [round(tail_ci[0], 6), round(tail_ci[1], 6)],
                "tail_cv": round(tail_cv, 6),
                "tail_drift_spearman": round(tail_drift, 6) if tail_drift is not None else None,
                "earlier_fastest_ms": round(earlier_fast_ms, 6) if earlier_fast_ms is not None else None,
                "segments": segments,
            }
        )

    total = sum(counts.values())
    if total == 0:
        overall = "no-data"
    elif counts["slowdown"] > 0 and counts["slowdown"] >= counts["no-steady-state"]:
        overall = "slowdown"
    elif counts["no-steady-state"] > total / 2.0 or (counts["steady-state"] == 0 and counts["no-steady-state"] > 0):
        overall = "no-steady-state"
    else:
        overall = "steady-state"

    if steady_blocks:
        pooled_vals = [v for vs in steady_blocks.values() for v in vs]
        steady_med = _median(pooled_vals)
        steady_ci, _ = hierarchical_bootstrap_ci(steady_blocks, bootstrap_iters=bootstrap_iters, seed=1)
    else:
        # Fall back to last-segment tails across all invocations if none reached steady-state.
        fallback_blocks = {
            r["invocation"]: [float(v) / 1e6 for v in inv_map[r["invocation"]][r["steady_start_iter"] :]]
            for r in inv_reports
        }
        pooled_vals = [v for vs in fallback_blocks.values() for v in vs]
        steady_med = _median(pooled_vals) if pooled_vals else 0.0
        steady_ci, _ = (
            hierarchical_bootstrap_ci(fallback_blocks, bootstrap_iters=bootstrap_iters, seed=1)
            if fallback_blocks
            else ([0.0, 0.0], [])
        )

    return {
        "classification": overall,
        "counts": counts,
        "n_invocations": total,
        "steady_median_ms": round(steady_med, 6),
        "steady_ci95_ms": [round(steady_ci[0], 6), round(steady_ci[1], 6)],
        "display_ms": format_masked(steady_med, steady_ci[0], steady_ci[1]),
        "invocations": inv_reports,
    }


def analyze_aa_control(
    raw_rows: list[dict[str, Any]],
    bootstrap_iters: int = 2000,
) -> dict[str, Any]:
    """Match is_aa_twin=True trials against primary twin in same (block, round)."""
    primaries: dict[tuple[Any, ...], list[float]] = defaultdict(list)
    primaries_loose: dict[tuple[Any, ...], list[float]] = defaultdict(list)
    twins: list[dict[str, Any]] = []

    for r in raw_rows:
        if r.get("exit_code", 0) != 0 or r.get("wall_ns") is None:
            continue
        is_twin = bool(r.get("is_aa_twin", False))
        kind = r.get("kind", "")
        key = (
            r.get("cell_id"),
            r.get("phase"),
            r.get("scale_n"),
            r.get("block"),
            r.get("round"),
        )
        loose_key = (r.get("cell_id"), r.get("block"), r.get("round"))
        if is_twin or kind == "aa_control":
            twins.append(r)
        else:
            primaries[key].append(float(r["wall_ns"]))
            primaries_loose[loose_key].append(float(r["wall_ns"]))

    pair_ratios_by_block: dict[Any, list[float]] = defaultdict(list)
    by_cell_blocks: dict[str, dict[Any, list[float]]] = defaultdict(lambda: defaultdict(list))
    n_pairs = 0

    for tr in twins:
        key = (
            tr.get("cell_id"),
            tr.get("phase"),
            tr.get("scale_n"),
            tr.get("block"),
            tr.get("round"),
        )
        loose_key = (tr.get("cell_id"), tr.get("block"), tr.get("round"))
        base_vals = primaries.get(key) or primaries_loose.get(loose_key)
        if not base_vals:
            continue
        base_ns = _median(base_vals)
        if base_ns <= 0.0:
            continue
        ratio = float(tr["wall_ns"]) / base_ns
        blk = tr.get("block", 0)
        pair_ratios_by_block[blk].append(ratio)
        by_cell_blocks[str(tr.get("cell_id", ""))][blk].append(ratio)
        n_pairs += 1

    if n_pairs == 0:
        return {
            "n_pairs": 0,
            "aa_ratio": None,
            "aa_ci95": None,
            "aa_half_width_pct": None,
            "verdict": "NO_DATA",
            "by_cell": {},
        }

    all_ratios = [v for vs in pair_ratios_by_block.values() for v in vs]
    aa_ratio = _median(all_ratios)
    ci95, _ = hierarchical_bootstrap_ci(pair_ratios_by_block, bootstrap_iters=bootstrap_iters, seed=1)
    lo, hi = ci95
    half_width_pct = ((hi - lo) / 2.0) * 100.0
    contains_one = lo <= 1.0 <= hi

    if contains_one and half_width_pct <= 3.0:
        verdict = "CLEAN"
    elif contains_one and half_width_pct <= 8.0:
        verdict = "MODERATE"
    elif (not contains_one) and half_width_pct <= 8.0 and max(abs(1.0 - lo), abs(hi - 1.0)) * 100.0 <= 8.0:
        verdict = "MODERATE"
    else:
        verdict = "NOISY"

    by_cell: dict[str, Any] = {}
    for cid, blk_map in sorted(by_cell_blocks.items()):
        c_ratios = [v for vs in blk_map.values() for v in vs]
        c_med = _median(c_ratios)
        c_ci, _ = hierarchical_bootstrap_ci(blk_map, bootstrap_iters=min(bootstrap_iters, 1000), seed=1)
        c_hw = ((c_ci[1] - c_ci[0]) / 2.0) * 100.0
        c_has_1 = c_ci[0] <= 1.0 <= c_ci[1]
        if c_has_1 and c_hw <= 3.0:
            c_v = "CLEAN"
        elif c_has_1 and c_hw <= 8.0:
            c_v = "MODERATE"
        else:
            c_v = "NOISY"
        by_cell[cid] = {
            "n_pairs": len(c_ratios),
            "aa_ratio": round(c_med, 6),
            "aa_ci95": [round(c_ci[0], 6), round(c_ci[1], 6)],
            "aa_half_width_pct": round(c_hw, 3),
            "verdict": c_v,
        }

    return {
        "n_pairs": n_pairs,
        "aa_ratio": round(aa_ratio, 6),
        "aa_ci95": [round(lo, 6), round(hi, 6)],
        "aa_half_width_pct": round(half_width_pct, 3),
        "verdict": verdict,
        "by_cell": by_cell,
    }


def fit_scale_funcs(
    cell_summaries: list[dict[str, Any]],
) -> dict[str, Any]:
    """OLS log-log regression of median_ms vs scale_n -> alpha, us/func, LOC/s, bytes/func."""
    grouped: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for c in cell_summaries:
        if c.get("scale_n") is None:
            continue
        if c.get("kind") != "compile" and not str(c.get("task", "")).startswith("scale_"):
            continue
        if c["median_ms"] <= 0 or int(c["scale_n"]) <= 0:
            continue
        task_prefix = "" if c["task"] == "scale_funcs" else f"{c['task']}:"
        key = f"{task_prefix}{c['lang']}:{c['backend']}:{c['profile']}:{c['track']}:{c['phase']}"
        grouped[key].append(c)

    fits: dict[str, Any] = {}
    for key, pts in sorted(grouped.items()):
        pts_sorted = sorted(pts, key=lambda r: int(r["scale_n"]))
        ns = [float(p["scale_n"]) for p in pts_sorted]
        ms = [float(p["median_ms"]) for p in pts_sorted]

        alpha: float | None = None
        intercept: float | None = None
        r2: float | None = None
        if len(pts_sorted) >= 2 and len(set(ns)) >= 2:
            xs = [math.log(n) for n in ns]
            ys = [math.log(m) for m in ms]
            mx = sum(xs) / len(xs)
            my = sum(ys) / len(ys)
            sxx = sum((x - mx) ** 2 for x in xs)
            sxy = sum((x - mx) * (y - my) for x, y in zip(xs, ys))
            syy = sum((y - my) ** 2 for y in ys)
            if sxx > 0.0:
                alpha = sxy / sxx
                intercept = my - alpha * mx
                if syy > 0.0:
                    ss_res = sum((y - (intercept + alpha * x)) ** 2 for x, y in zip(xs, ys))
                    r2 = max(0.0, min(1.0, 1.0 - ss_res / syy))
                else:
                    r2 = 1.0

        curve_points: list[dict[str, Any]] = []
        for p in pts_sorted:
            n_val = int(p["scale_n"])
            med_ms = float(p["median_ms"])
            us_per_func = (med_ms * 1000.0) / n_val
            loc = p.get("loc")
            loc_per_sec = (float(loc) / (med_ms / 1000.0)) if (loc and med_ms > 0) else None
            b_bytes = p.get("binary_bytes") or p.get("stripped_bytes")
            bytes_per_func = (float(b_bytes) / n_val) if b_bytes else None
            curve_points.append(
                {
                    "scale_n": n_val,
                    "median_ms": round(med_ms, 6),
                    "ci95_ms": p.get("ci95_ms"),
                    "us_per_func": round(us_per_func, 4),
                    "loc_per_sec": round(loc_per_sec, 2) if loc_per_sec is not None else None,
                    "bytes_per_func": round(bytes_per_func, 2) if bytes_per_func is not None else None,
                    "peak_rss_mb": p.get("peak_rss_mb"),
                }
            )

        largest = curve_points[-1]
        first = pts_sorted[0]
        fits[key] = {
            "task": first["task"],
            "lang": first["lang"],
            "backend": first["backend"],
            "profile": first["profile"],
            "track": first["track"],
            "phase": first["phase"],
            "alpha": round(alpha, 5) if alpha is not None else None,
            "intercept": round(intercept, 5) if intercept is not None else None,
            "r2": round(r2, 5) if r2 is not None else None,
            "max_scale_n": largest["scale_n"],
            "us_per_func": largest["us_per_func"],
            "loc_per_sec": largest["loc_per_sec"],
            "bytes_per_func": largest["bytes_per_func"],
            "points": curve_points,
        }
    return fits


def pareto_frontier_2d(
    points: list[dict[str, Any]],
    x_key: str,
    y_key: str,
) -> list[dict[str, Any]]:
    """Return 2D non-dominated set minimizing both x_key and y_key, sorted by x."""
    valid = [
        p
        for p in points
        if p.get(x_key) is not None
        and p.get(y_key) is not None
        and math.isfinite(float(p[x_key]))
        and math.isfinite(float(p[y_key]))
    ]
    valid.sort(key=lambda p: (float(p[x_key]), float(p[y_key])))
    frontier: list[dict[str, Any]] = []
    best_y = math.inf
    for p in valid:
        y = float(p[y_key])
        if y < best_y - 1e-12:
            frontier.append(p)
            best_y = y
    return frontier


def compute_pareto_frontiers(cell_summaries: list[dict[str, Any]]) -> dict[str, Any]:
    """Compute compile_vs_runtime, runtime_vs_rss, and runtime_vs_gz Pareto frontiers."""
    runtime_by_cell: dict[str, dict[str, Any]] = {}
    compile_by_cell: dict[str, dict[str, Any]] = {}
    for c in cell_summaries:
        if c.get("scale_n") is not None:
            continue
        if c["kind"] == "runtime" and c["phase"] == "exec":
            runtime_by_cell[c["cell_id"]] = c
        elif c["kind"] == "compile" and c["phase"] == "cold-build":
            compile_by_cell[c["cell_id"]] = c

    by_task_cr: dict[str, list[dict[str, Any]]] = defaultdict(list)
    by_task_rss: dict[str, list[dict[str, Any]]] = defaultdict(list)
    by_task_gz: dict[str, list[dict[str, Any]]] = defaultdict(list)

    for cid, rt in runtime_by_cell.items():
        task = rt["task"]
        base_pt = {
            "cell_id": cid,
            "task": task,
            "lang": rt["lang"],
            "backend": rt["backend"],
            "profile": rt["profile"],
            "track": rt["track"],
            "runtime_ms": rt["median_ms"],
        }
        if cid in compile_by_cell:
            pt = dict(base_pt)
            pt["compile_ms"] = compile_by_cell[cid]["median_ms"]
            by_task_cr[task].append(pt)
        if rt.get("peak_rss_mb") is not None:
            pt = dict(base_pt)
            pt["peak_rss_mb"] = rt["peak_rss_mb"]
            by_task_rss[task].append(pt)
        if rt.get("gz_bytes") is not None:
            pt = dict(base_pt)
            pt["gz_bytes"] = rt["gz_bytes"]
            by_task_gz[task].append(pt)

    return {
        "compile_vs_runtime": {
            t: pareto_frontier_2d(pts, "compile_ms", "runtime_ms") for t, pts in sorted(by_task_cr.items())
        },
        "runtime_vs_rss": {
            t: pareto_frontier_2d(pts, "runtime_ms", "peak_rss_mb") for t, pts in sorted(by_task_rss.items())
        },
        "runtime_vs_gz": {
            t: pareto_frontier_2d(pts, "runtime_ms", "gz_bytes") for t, pts in sorted(by_task_gz.items())
        },
    }


def _select_baseline(
    candidates: list[dict[str, Any]],
    baseline_pref: tuple[str, ...],
) -> dict[str, Any] | None:
    track_order = {"strict-algo": 0, "idiomatic-safe": 1, "verified": 2, "tuned": 3}
    for pref in baseline_pref:
        parts = pref.split(":")
        matches: list[dict[str, Any]] = []
        for c in candidates:
            key3 = f"{c['lang']}:{c['backend']}:{c['profile']}"
            key4 = f"{key3}:{c['track']}"
            if (len(parts) == 4 and key4 == pref) or (len(parts) == 3 and key3 == pref):
                matches.append(c)
        if matches:
            matches.sort(key=lambda c: track_order.get(c["track"], 99))
            return matches[0]
    return None


PMU_COUNTER_FIELDS: tuple[str, ...] = (
    "instructions",
    "cycles",
    "ref_cycles",
    "branch_instructions",
    "branch_misses",
    "cache_references",
    "cache_misses",
    "l1d_load_misses",
    "dtlb_load_misses",
    "itlb_load_misses",
    "page_faults",
    "context_switches",
    "cpu_migrations",
)


def _summarize_pmu(rows: list[dict[str, Any]]) -> dict[str, float | None]:
    out: dict[str, float | None] = {}
    for f in PMU_COUNTER_FIELDS:
        vals = [
            float(r["pmu"][f])
            for r in rows
            if isinstance(r.get("pmu"), dict) and r["pmu"].get(f) is not None
        ]
        out[f] = round(_median(vals), 3) if vals else None

    ipcs: list[float] = []
    ghz_vals: list[float] = []
    turbo_vals: list[float] = []
    br_miss_pcts: list[float] = []
    cache_miss_pcts: list[float] = []
    cache_mpkis: list[float] = []
    l1d_mpkis: list[float] = []
    dtlb_mpkis: list[float] = []
    cov_vals: list[float] = []

    for r in rows:
        pmu = r.get("pmu")
        if not isinstance(pmu, dict):
            continue
        ins = pmu.get("instructions")
        cyc = pmu.get("cycles")
        ref_cyc = pmu.get("ref_cycles")
        br_ins = pmu.get("branch_instructions")
        br_mis = pmu.get("branch_misses")
        c_ref = pmu.get("cache_references")
        c_mis = pmu.get("cache_misses")
        l1d_mis = pmu.get("l1d_load_misses")
        dtlb_mis = pmu.get("dtlb_load_misses")
        cov = pmu.get("pmu_min_coverage")
        wall_ns = r.get("wall_ns")

        if ins is not None and cyc is not None and float(cyc) > 0.0:
            ipcs.append(float(ins) / float(cyc))
        if cyc is not None and wall_ns is not None and float(wall_ns) > 0.0:
            ghz_vals.append(float(cyc) / float(wall_ns))
        if cyc is not None and ref_cyc is not None and float(ref_cyc) > 0.0:
            turbo_vals.append(float(cyc) / float(ref_cyc))
        if br_mis is not None and br_ins is not None and float(br_ins) > 0.0:
            br_miss_pcts.append(100.0 * float(br_mis) / float(br_ins))
        if c_mis is not None and c_ref is not None and float(c_ref) > 0.0:
            cache_miss_pcts.append(100.0 * float(c_mis) / float(c_ref))
        if c_mis is not None and ins is not None and float(ins) > 0.0:
            cache_mpkis.append(1000.0 * float(c_mis) / float(ins))
        if l1d_mis is not None and ins is not None and float(ins) > 0.0:
            l1d_mpkis.append(1000.0 * float(l1d_mis) / float(ins))
        if dtlb_mis is not None and ins is not None and float(ins) > 0.0:
            dtlb_mpkis.append(1000.0 * float(dtlb_mis) / float(ins))
        if cov is not None:
            cov_vals.append(float(cov))

    if ipcs:
        out["ipc"] = round(_median(ipcs), 4)
    elif out["instructions"] is not None and out["cycles"] is not None and out["cycles"] > 0.0:
        out["ipc"] = round(out["instructions"] / out["cycles"], 4)
    else:
        out["ipc"] = None

    out["effective_ghz"] = round(_median(ghz_vals), 4) if ghz_vals else None
    out["effective_ghz_cv"] = round(_sample_cv(ghz_vals), 6) if len(ghz_vals) >= 2 else None

    if turbo_vals:
        out["turbo_ratio"] = round(_median(turbo_vals), 4)
    elif out["cycles"] is not None and out["ref_cycles"] is not None and out["ref_cycles"] > 0.0:
        out["turbo_ratio"] = round(out["cycles"] / out["ref_cycles"], 4)
    else:
        out["turbo_ratio"] = None

    if br_miss_pcts:
        out["branch_miss_rate_pct"] = round(_median(br_miss_pcts), 4)
    elif (
        out["branch_misses"] is not None
        and out["branch_instructions"] is not None
        and out["branch_instructions"] > 0.0
    ):
        out["branch_miss_rate_pct"] = round(100.0 * out["branch_misses"] / out["branch_instructions"], 4)
    else:
        out["branch_miss_rate_pct"] = None

    if cache_miss_pcts:
        out["cache_miss_rate_pct"] = round(_median(cache_miss_pcts), 4)
    elif (
        out["cache_misses"] is not None
        and out["cache_references"] is not None
        and out["cache_references"] > 0.0
    ):
        out["cache_miss_rate_pct"] = round(100.0 * out["cache_misses"] / out["cache_references"], 4)
    else:
        out["cache_miss_rate_pct"] = None

    if cache_mpkis:
        out["cache_mpki"] = round(_median(cache_mpkis), 4)
    elif out["cache_misses"] is not None and out["instructions"] is not None and out["instructions"] > 0.0:
        out["cache_mpki"] = round(1000.0 * out["cache_misses"] / out["instructions"], 4)
    else:
        out["cache_mpki"] = None

    if l1d_mpkis:
        out["l1d_mpki"] = round(_median(l1d_mpkis), 4)
    elif out["l1d_load_misses"] is not None and out["instructions"] is not None and out["instructions"] > 0.0:
        out["l1d_mpki"] = round(1000.0 * out["l1d_load_misses"] / out["instructions"], 4)
    else:
        out["l1d_mpki"] = None

    if dtlb_mpkis:
        out["dtlb_mpki"] = round(_median(dtlb_mpkis), 4)
    elif out["dtlb_load_misses"] is not None and out["instructions"] is not None and out["instructions"] > 0.0:
        out["dtlb_mpki"] = round(1000.0 * out["dtlb_load_misses"] / out["instructions"], 4)
    else:
        out["dtlb_mpki"] = None

    out["pmu_min_coverage"] = round(min(cov_vals), 6) if cov_vals else None
    return out


def compute_ambiguity_budget(
    rows: list[dict[str, Any]],
    track: str,
    median_ms: float,
    noise: dict[str, float | None],
    pmu_medians: dict[str, float | None],
) -> dict[str, Any]:
    """Quantify measurement ambiguity sources and classify dominant jitter driver."""
    wall_ms = [float(r["wall_ns"]) / 1e6 for r in rows if r.get("wall_ns") is not None]
    wall_cv = _sample_cv(wall_ms)

    ins_vals = [
        float(r["pmu"]["instructions"])
        for r in rows
        if isinstance(r.get("pmu"), dict) and r["pmu"].get("instructions") is not None
    ]
    ins_cv = _sample_cv(ins_vals) if len(ins_vals) >= 2 else None

    cyc_vals = [
        float(r["pmu"]["cycles"])
        for r in rows
        if isinstance(r.get("pmu"), dict) and r["pmu"].get("cycles") is not None
    ]
    cycles_cv = _sample_cv(cyc_vals) if len(cyc_vals) >= 2 else None

    cpu_wall_ratios: list[float] = []
    for r in rows:
        w_ns = r.get("wall_ns")
        cu = r.get("cpu_user_us")
        cs = r.get("cpu_sys_us")
        if w_ns is not None and float(w_ns) > 0.0 and (cu is not None or cs is not None):
            cpu_us = float(cu or 0.0) + float(cs or 0.0)
            cpu_wall_ratios.append(cpu_us / (float(w_ns) / 1000.0))
    cpu_wall_ratio = _median(cpu_wall_ratios) if cpu_wall_ratios else None
    hidden_threads_flag = bool(track != "tuned" and cpu_wall_ratio is not None and cpu_wall_ratio > 1.08)

    nivcsw_vals = [float(r["nivcsw"]) for r in rows if r.get("nivcsw") is not None]
    preemption_rate = (
        sum(1 for v in nivcsw_vals if v > 0.0) / len(nivcsw_vals) if nivcsw_vals else None
    )
    median_nivcsw = _median(nivcsw_vals) if nivcsw_vals else None

    nvcsw_vals = [float(r["nvcsw"]) for r in rows if r.get("nvcsw") is not None]
    median_nvcsw = _median(nvcsw_vals) if nvcsw_vals else None

    maj_flt_vals = [float(r["maj_flt"]) for r in rows if r.get("maj_flt") is not None]
    major_fault_rate = (
        sum(1 for v in maj_flt_vals if v > 0.0) / len(maj_flt_vals) if maj_flt_vals else None
    )

    min_flt_vals = [float(r["min_flt"]) for r in rows if r.get("min_flt") is not None]
    median_min_flt = _median(min_flt_vals) if min_flt_vals else None

    mig_vals = [
        float(r["pmu"]["cpu_migrations"])
        for r in rows
        if isinstance(r.get("pmu"), dict) and r["pmu"].get("cpu_migrations") is not None
    ]
    cpu_migration_rate = (
        sum(1 for v in mig_vals if v > 0.0) / len(mig_vals) if mig_vals else None
    )

    freqs: list[float] = []
    for r in rows:
        for fk in ("cpu_freq_before_khz", "cpu_freq_after_khz"):
            fv = r.get(fk)
            if fv is not None:
                freqs.append(float(fv))
    freq_spread_pct: float | None = None
    if len(freqs) >= 2:
        med_f = _median(freqs)
        freq_spread_pct = ((max(freqs) - min(freqs)) / med_f * 100.0) if med_f > 0.0 else 0.0

    temps: list[float] = []
    for r in rows:
        for tk in ("cpu_temp_before_c", "cpu_temp_after_c", "cpu_temp_c"):
            tv = r.get(tk)
            if tv is not None:
                temps.append(float(tv))
    temp_delta_c = round(max(temps) - min(temps), 2) if len(temps) >= 2 else None

    throttle_vals = [int(r["thermal_throttle_delta"]) for r in rows if r.get("thermal_throttle_delta") is not None]
    thermal_throttle_events = sum(throttle_vals) if throttle_vals else None

    steal_vals = [float(r["host_steal_pct"]) for r in rows if r.get("host_steal_pct") is not None]
    steal_pct_max = max(steal_vals) if steal_vals else None

    spawn_dominated = bool(median_ms < 2.0)
    pmu_min_coverage = pmu_medians.get("pmu_min_coverage")
    eff_ghz_cv = pmu_medians.get("effective_ghz_cv")
    eta2 = noise.get("env_pad_eta2")
    drift = noise.get("drift_spearman")

    pmu_reliable = pmu_min_coverage is None or pmu_min_coverage >= 0.90
    preempt_contended = bool(
        preemption_rate is not None
        and preemption_rate > 0.25
        and median_nivcsw is not None
        and median_nivcsw >= 4.0
        and (
            (cpu_wall_ratio is not None and cpu_wall_ratio < 0.95)
            or median_nivcsw >= max(4.0, median_ms / 10.0)
        )
    )

    flags: list[str] = []
    if median_ms < 2.0:
        flags.append("spawn-dominated")
    if hidden_threads_flag:
        flags.append("hidden-threads")
    if preempt_contended:
        flags.append("preempted")
    if cpu_wall_ratio is not None and cpu_wall_ratio < 0.90 and median_ms >= 2.0:
        flags.append("cpu-underutilized")
    if major_fault_rate is not None and major_fault_rate > 0.0:
        flags.append("major-faults")
    if (eff_ghz_cv or 0.0) >= 0.015 or (freq_spread_pct or 0.0) >= 5.0:
        flags.append("dvfs-jitter")
    if (thermal_throttle_events or 0) > 0:
        flags.append("thermal-throttled")
    if (steal_pct_max or 0.0) >= 1.0:
        flags.append("vm-steal")
    if pmu_min_coverage is not None and pmu_min_coverage < 0.95:
        flags.append("pmu-multiplexed")
    if pmu_reliable and ins_cv is not None and ins_cv >= 0.01:
        flags.append("non-deterministic-insns")
    if eta2 is not None and eta2 >= 0.25:
        flags.append("env-pad-sensitive")
    if drift is not None and abs(drift) >= 0.5:
        flags.append("thermal-drift")

    if wall_cv < 0.01:
        dominant_source = "clean"
    elif median_ms < 2.0:
        dominant_source = "spawn-granularity"
    elif (steal_pct_max or 0.0) >= 1.0:
        dominant_source = "vm-steal"
    elif preempt_contended or (cpu_wall_ratio is not None and cpu_wall_ratio < 0.90):
        dominant_source = "os-preemption-or-io"
    elif pmu_reliable and (ins_cv or 0.0) >= 0.01 and (ins_cv or 0.0) >= 0.5 * wall_cv:
        dominant_source = "non-deterministic-work"
    elif (eff_ghz_cv or 0.0) >= 0.015 and (cycles_cv is not None and cycles_cv < 0.7 * wall_cv):
        dominant_source = "dvfs-clock-jitter"
    elif pmu_reliable and (cycles_cv or 0.0) >= 0.01 and (ins_cv is not None and ins_cv < 0.005):
        dominant_source = "microarch-or-cache"
    elif (eta2 or 0.0) >= 0.25:
        dominant_source = "memory-layout"
    else:
        dominant_source = "mixed-env-noise"

    return {
        "wall_cv": round(wall_cv, 6),
        "ins_cv": round(ins_cv, 6) if ins_cv is not None else None,
        "cycles_cv": round(cycles_cv, 6) if cycles_cv is not None else None,
        "cpu_wall_ratio": round(cpu_wall_ratio, 4) if cpu_wall_ratio is not None else None,
        "hidden_threads_flag": hidden_threads_flag,
        "preemption_rate": round(preemption_rate, 4) if preemption_rate is not None else None,
        "median_nivcsw": round(median_nivcsw, 3) if median_nivcsw is not None else None,
        "median_nvcsw": round(median_nvcsw, 3) if median_nvcsw is not None else None,
        "major_fault_rate": round(major_fault_rate, 4) if major_fault_rate is not None else None,
        "median_min_flt": round(median_min_flt, 3) if median_min_flt is not None else None,
        "cpu_migration_rate": round(cpu_migration_rate, 4) if cpu_migration_rate is not None else None,
        "freq_spread_pct": round(freq_spread_pct, 3) if freq_spread_pct is not None else None,
        "temp_delta_c": temp_delta_c,
        "thermal_throttle_events": thermal_throttle_events,
        "steal_pct_max": round(steal_pct_max, 3) if steal_pct_max is not None else None,
        "spawn_dominated": spawn_dominated,
        "pmu_min_coverage": pmu_min_coverage,
        "flags": flags,
        "dominant_source": dominant_source,
    }


def _infer_pmu_status(manifest: dict[str, Any], raw_rows: list[dict[str, Any]]) -> tuple[bool, str]:
    """Determine whether hardware PMU counters were active and why if unavailable."""
    cfg = manifest.get("config", {}) if isinstance(manifest.get("config"), dict) else {}
    mach = manifest.get("machine", {}) if isinstance(manifest.get("machine"), dict) else {}
    paranoid = mach.get("perf_event_paranoid")

    any_hw = False
    errnos: list[int] = []
    min_cov: float | None = None
    for r in raw_rows:
        pmu = r.get("pmu")
        if not isinstance(pmu, dict):
            continue
        if (
            (pmu.get("pmu_hw_active") or 0) > 0
            or pmu.get("instructions") is not None
            or pmu.get("cycles") is not None
        ):
            any_hw = True
        cov = pmu.get("pmu_min_coverage")
        if cov is not None:
            fcov = float(cov)
            min_cov = fcov if min_cov is None else min(min_cov, fcov)
        pe = pmu.get("pmu_errno")
        if pe is not None:
            errnos.append(int(pe))

    if any_hw:
        if min_cov is not None and min_cov < 0.95:
            return True, f"ok (multiplexed min_cov={min_cov:.2f})"
        return True, "ok"

    for container in (manifest, cfg, mach, manifest.get("pmu") if isinstance(manifest.get("pmu"), dict) else {}):
        if container.get("pmu_reason"):
            return bool(container.get("pmu_hw_ok", False)), str(container["pmu_reason"])

    if errnos:
        code = errnos[0]
        if code in (1, 13):
            if paranoid is not None:
                return False, f"permission denied (errno={code}, perf_event_paranoid={paranoid})"
            return False, f"permission denied (errno={code})"
        if code in (2, 95):
            return False, f"unsupported HW PMU (errno={code}, virtualized/no PMU)"
        return False, f"perf_event_open failed (errno={code})"

    if cfg.get("pmu") is False or cfg.get("no_pmu") is True:
        return False, "disabled by config"
    if paranoid is not None and int(paranoid) >= 2:
        return False, f"restricted (perf_event_paranoid={paranoid})"
    if not raw_rows:
        return False, "no trials"
    return False, "unavailable"


def summarize_campaign(
    campaign_dir: Path,
    bootstrap_iters: int = 2000,
    baseline_pref: tuple[str, ...] = DEFAULT_BASELINE_PREF,
) -> dict[str, Any]:
    """Compute complete statistical summary for a campaign shard and write summary.json."""
    campaign_dir = Path(campaign_dir)
    manifest_path = campaign_dir / "manifest.json"
    raw_path = schema.find_raw_jsonl(campaign_dir)
    manifest = json.loads(manifest_path.read_text()) if manifest_path.exists() else {}

    raw_rows: list[dict[str, Any]] = []
    if raw_path is not None:
        for _lineno, line in schema.iter_raw_jsonl(raw_path):
            raw_rows.append(json.loads(line))

    manifest_cells: dict[str, dict[str, Any]] = manifest.get("cells", {})

    # Separate main rows from A/A twins.
    groups: dict[tuple[str, str, str, Any], list[dict[str, Any]]] = defaultdict(list)
    failed_counts: dict[tuple[str, str, str, Any], int] = defaultdict(int)
    jit_rows_by_cell: dict[str, dict[Any, list[tuple[int, float]]]] = defaultdict(lambda: defaultdict(list))

    for r in raw_rows:
        if bool(r.get("is_aa_twin", False)) or r.get("kind") == "aa_control":
            continue
        key = (
            str(r.get("cell_id", "")),
            str(r.get("kind", "")),
            str(r.get("phase", "")),
            r.get("scale_n"),
        )
        # For bad-edit compile-stress checks, nonzero exit code is expected.
        if r.get("exit_code", 0) != 0 and r.get("phase") != "bad-edit":
            failed_counts[key] += 1
            continue
        if r.get("wall_ns") is None:
            failed_counts[key] += 1
            continue
        groups[key].append(r)
        if r.get("kind") == "jit_iter":
            blk = r.get("block", 0)
            rnd = int(r.get("round", 0))
            jit_rows_by_cell[str(r.get("cell_id", ""))][blk].append((rnd, float(r["wall_ns"])))

    # Build per-group summaries and retain block->round maps for paired ratio bootstrap.
    cell_summaries: list[dict[str, Any]] = []
    block_round_maps: dict[tuple[str, str, str, Any], dict[Any, dict[Any, list[float]]]] = {}

    for key, rows in sorted(groups.items(), key=lambda kv: (kv[0][0], kv[0][1], kv[0][2], str(kv[0][3]))):
        cell_id, kind, phase, scale_n = key
        sample0 = rows[0]
        wall_ms = [float(r["wall_ns"]) / 1e6 for r in rows]
        ordered_ms = sorted(wall_ms)
        med_ms = _median(wall_ms)
        mean_ms = sum(wall_ms) / len(wall_ms)
        p10_ms = _percentile(ordered_ms, 0.10)
        p25_ms = _percentile(ordered_ms, 0.25)
        p75_ms = _percentile(ordered_ms, 0.75)
        p90_ms = _percentile(ordered_ms, 0.90)
        iqr_ms = p75_ms - p25_ms
        cv = _sample_cv(wall_ms)

        blocks_flat: dict[Any, list[float]] = defaultdict(list)
        blk_rnd: dict[Any, dict[Any, list[float]]] = defaultdict(lambda: defaultdict(list))
        for r, ms in zip(rows, wall_ms):
            blk = r.get("block", 0)
            rnd = r.get("round", 0)
            blocks_flat[blk].append(ms)
            blk_rnd[blk][rnd].append(ms)
        block_round_maps[key] = blk_rnd

        ci95_ms, _ = hierarchical_bootstrap_ci(blocks_flat, bootstrap_iters=bootstrap_iters, seed=1)

        rss_vals = [float(r["peak_rss_kib"]) / 1024.0 for r in rows if r.get("peak_rss_kib") is not None]
        cg_vals = [
            float(r["cgroup_mem_peak_kib"]) / 1024.0 for r in rows if r.get("cgroup_mem_peak_kib") is not None
        ]
        cpu_vals = [
            (float(r.get("cpu_user_us", 0) or 0) + float(r.get("cpu_sys_us", 0) or 0)) / 1000.0
            for r in rows
            if r.get("cpu_user_us") is not None or r.get("cpu_sys_us") is not None
        ]

        noise = compute_noise_decomposition(rows)
        pmu_medians = _summarize_pmu(rows)
        lat_rows = [r["latency_stats"] for r in rows if isinstance(r.get("latency_stats"), dict)]
        latency_stats: dict[str, float] | None = None
        if lat_rows:
            lat_acc: dict[str, float] = {}
            for lk in ("p50_us", "p95_us", "p99_us", "req_per_sec"):
                lvs = [
                    float(d[lk])
                    for d in lat_rows
                    if d.get(lk) is not None and math.isfinite(float(d[lk]))
                ]
                if lvs:
                    lat_acc[lk] = round(_median(lvs), 3)
            if lat_acc:
                latency_stats = lat_acc
        track = sample0.get("track") or (cell_id.split(":")[4] if cell_id.count(":") >= 4 else "")
        variant = sample0.get("variant") or (cell_id.split(":")[5] if cell_id.count(":") >= 5 else "")
        ambiguity = compute_ambiguity_budget(rows, track, med_ms, noise, pmu_medians)
        meta = manifest_cells.get(cell_id, {})
        if not variant:
            variant = str(meta.get("variant") or "")

        size_meta = (
            (meta.get("by_scale_n") or {}).get(str(scale_n))
            if scale_n is not None and isinstance(meta.get("by_scale_n"), dict)
            else None
        ) or {}
        entry: dict[str, Any] = {
            "cell_id": cell_id,
            "task": sample0.get("task") or (cell_id.split(":")[0] if ":" in cell_id else ""),
            "lang": sample0.get("lang") or (cell_id.split(":")[1] if cell_id.count(":") >= 4 else ""),
            "backend": sample0.get("backend") or (cell_id.split(":")[2] if cell_id.count(":") >= 4 else ""),
            "profile": sample0.get("profile") or (cell_id.split(":")[3] if cell_id.count(":") >= 4 else ""),
            "track": track,
            **({"variant": variant} if variant else {}),
            "workload": sample0.get("workload"),
            "kind": kind,
            "phase": phase,
            "scale_n": scale_n,
            "n": len(rows),
            "failed_trials": failed_counts.get(key, 0),
            "median_ms": round(med_ms, 6),
            "mean_ms": round(mean_ms, 6),
            "min_ms": round(ordered_ms[0], 6),
            "p10_ms": round(p10_ms, 6),
            "p90_ms": round(p90_ms, 6),
            "iqr_ms": round(iqr_ms, 6),
            "cv": round(cv, 6),
            "ci95_ms": [round(ci95_ms[0], 6), round(ci95_ms[1], 6)],
            "display_ms": format_masked(med_ms, ci95_ms[0], ci95_ms[1]),
            "peak_rss_mb": round(_median(rss_vals), 3) if rss_vals else None,
            "max_rss_mb": round(max(rss_vals), 3) if rss_vals else None,
            "cgroup_peak_mb": round(_median(cg_vals), 3) if cg_vals else None,
            "cpu_ms": round(_median(cpu_vals), 6) if cpu_vals else None,
            "pmu_medians": pmu_medians,
            **({"latency_stats": latency_stats} if latency_stats else {}),
            "ambiguity": ambiguity,
            "intra_block_cv": noise["intra_block_cv"],
            "inter_block_cv": noise["inter_block_cv"],
            "env_pad_eta2": noise["env_pad_eta2"],
            "drift_spearman": noise["drift_spearman"],
            "ratio": None,
            "ratio_ci95": None,
            "baseline_cell_id": None,
            "gz_bytes": size_meta.get("gz_bytes", meta.get("gz_bytes")),
            "loc": size_meta.get("loc", meta.get("loc")),
            "token_count": size_meta.get("token_count", meta.get("token_count")),
            "binary_bytes": size_meta.get("binary_bytes", meta.get("binary_bytes")),
            "stripped_bytes": size_meta.get("stripped_bytes", meta.get("stripped_bytes")),
            "source_file": meta.get("source_file"),
            "source_sha256": size_meta.get("source_sha256", meta.get("source_sha256")),
            "binary_sha256": size_meta.get("binary_sha256", meta.get("binary_sha256")),
            "stdout_sha256": size_meta.get("stdout_sha256") if scale_n is not None else meta.get("stdout_sha256"),
            "stdin_sha256": meta.get("stdin_sha256"),
            "sample_output": size_meta.get("sample_output") if scale_n is not None else meta.get("sample_output"),
            "verified": meta.get("verified"),
            "badges": meta.get("badges", []),
        }
        cell_summaries.append(entry)

    # Paired ratio bootstrap vs per-task baseline cell.
    by_task_slice: dict[tuple[str, str, str, Any], list[dict[str, Any]]] = defaultdict(list)
    for c in cell_summaries:
        by_task_slice[(c["task"], c["kind"], c["phase"], c["scale_n"])].append(c)

    # Collect per-config ratio bootstrap draws for cross-task geometric mean CIs.
    runtime_ratio_draws: dict[str, list[tuple[str, float, list[float]]]] = defaultdict(list)
    compile_ratio_draws: dict[str, list[tuple[str, float, list[float]]]] = defaultdict(list)

    for (task, kind, phase, scale_n), slice_cells in by_task_slice.items():
        base = _select_baseline(slice_cells, baseline_pref)
        if base is None:
            continue
        base_key = (base["cell_id"], kind, phase, scale_n)
        base_br = block_round_maps[base_key]
        for c in slice_cells:
            c["baseline_cell_id"] = base["cell_id"]
            if c["cell_id"] == base["cell_id"]:
                c["ratio"] = 1.0
                c["ratio_ci95"] = [1.0, 1.0]
                draws = [1.0] * bootstrap_iters
            else:
                c_key = (c["cell_id"], kind, phase, scale_n)
                ratio, ratio_ci, draws = paired_ratio_bootstrap(
                    block_round_maps[c_key],
                    base_br,
                    bootstrap_iters=bootstrap_iters,
                    seed=1,
                )
                c["ratio"] = round(ratio, 5) if ratio is not None else None
                c["ratio_ci95"] = [round(ratio_ci[0], 5), round(ratio_ci[1], 5)] if ratio_ci else None
            if c["ratio"] is not None and c["ratio"] > 0.0 and draws and scale_n is None:
                cfg_key = f"{c['lang']}:{c['backend']}:{c['profile']}:{c['track']}" + (
                    f":{c['variant']}" if c.get("variant") else ""
                )
                if kind == "runtime" and phase == "exec":
                    runtime_ratio_draws[cfg_key].append((task, float(c["ratio"]), draws))
                elif kind == "compile" and phase == "cold-build":
                    compile_ratio_draws[cfg_key].append((task, float(c["ratio"]), draws))

    def _compute_geomeans(
        draw_map: dict[str, list[tuple[str, float, list[float]]]],
    ) -> dict[str, Any]:
        out: dict[str, Any] = {}
        for cfg_key, task_items in sorted(draw_map.items()):
            lang, backend, profile, track = cfg_key.split(":", 3)
            ratios = [r for _, r, _ in task_items if r > 0.0]
            if not ratios:
                continue
            gm = math.exp(sum(math.log(r) for r in ratios) / len(ratios))
            min_len = min(len(d) for _, _, d in task_items)
            boot_gms: list[float] = []
            for i in range(min_len):
                vals_i = [d[i] for _, _, d in task_items if d[i] > 0.0]
                if len(vals_i) == len(task_items):
                    boot_gms.append(math.exp(sum(math.log(v) for v in vals_i) / len(vals_i)))
            if boot_gms:
                ordered_gm = sorted(boot_gms)
                gm_ci = [_percentile(ordered_gm, 0.025), _percentile(ordered_gm, 0.975)]
            else:
                gm_ci = [gm, gm]
            out[cfg_key] = {
                "lang": lang,
                "backend": backend,
                "profile": profile,
                "track": track,
                "geomean_ratio": round(gm, 5),
                "ci95": [round(gm_ci[0], 5), round(gm_ci[1], 5)],
                "display_ratio": format_masked(gm, gm_ci[0], gm_ci[1], unit="x"),
                "n_tasks": len(task_items),
                "tasks": sorted(t for t, _, _ in task_items),
            }
        return out

    geomean_by_config = _compute_geomeans(runtime_ratio_draws)
    geomean_compile_by_config = _compute_geomeans(compile_ratio_draws)

    # A/A control analysis.
    aa_control = analyze_aa_control(raw_rows, bootstrap_iters=bootstrap_iters)

    # Campaign-wide noise dynamics summary.
    intra_vals = [c["intra_block_cv"] for c in cell_summaries if c["intra_block_cv"] is not None]
    inter_vals = [c["inter_block_cv"] for c in cell_summaries if c["inter_block_cv"] is not None]
    eta_vals = [c["env_pad_eta2"] for c in cell_summaries if c["env_pad_eta2"] is not None]
    drift_vals = [c["drift_spearman"] for c in cell_summaries if c["drift_spearman"] is not None]

    noise_dynamics = {
        "median_intra_block_cv": round(_median(intra_vals), 6) if intra_vals else None,
        "median_inter_block_cv": round(_median(inter_vals), 6) if inter_vals else None,
        "median_env_pad_eta2": round(_median(eta_vals), 6) if eta_vals else None,
        "median_drift_spearman": round(_median(drift_vals), 6) if drift_vals else None,
        "env_pad_sensitive_cells": [
            c["cell_id"]
            for c in cell_summaries
            if c["env_pad_eta2"] is not None and c["env_pad_eta2"] >= 0.25
        ],
        "drifting_cells": [
            c["cell_id"]
            for c in cell_summaries
            if c["drift_spearman"] is not None and abs(c["drift_spearman"]) >= 0.5
        ],
    }

    # Campaign-wide ambiguity & PMU health summary.
    ins_cvs = [c["ambiguity"]["ins_cv"] for c in cell_summaries if c["ambiguity"]["ins_cv"] is not None]
    cyc_cvs = [c["ambiguity"]["cycles_cv"] for c in cell_summaries if c["ambiguity"]["cycles_cv"] is not None]
    ghz_cvs = [
        c["pmu_medians"]["effective_ghz_cv"]
        for c in cell_summaries
        if c["pmu_medians"].get("effective_ghz_cv") is not None
    ]
    preempt_rates = [
        c["ambiguity"]["preemption_rate"]
        for c in cell_summaries
        if c["ambiguity"]["preemption_rate"] is not None
    ]
    amb_flag_counts: dict[str, int] = defaultdict(int)
    hidden_thread_cells: list[str] = []
    for c in cell_summaries:
        amb = c["ambiguity"]
        for fl in amb.get("flags", []):
            amb_flag_counts[fl] += 1
        if amb.get("hidden_threads_flag"):
            hidden_thread_cells.append(c["cell_id"])
    pmu_hw_ok, pmu_reason = _infer_pmu_status(manifest, raw_rows)
    ambiguity_summary = {
        "median_ins_cv": round(_median(ins_cvs), 6) if ins_cvs else None,
        "median_cycles_cv": round(_median(cyc_cvs), 6) if cyc_cvs else None,
        "median_effective_ghz_cv": round(_median(ghz_cvs), 6) if ghz_cvs else None,
        "median_preemption_rate": round(_median(preempt_rates), 4) if preempt_rates else None,
        "pmu_hw_ok": pmu_hw_ok,
        "pmu_reason": pmu_reason,
        "flag_counts": dict(sorted(amb_flag_counts.items())),
        "hidden_thread_cells": hidden_thread_cells,
    }

    # JIT warmup changepoint analysis.
    jit_warmup: dict[str, Any] = {}
    for cid, blk_map in sorted(jit_rows_by_cell.items()):
        inv_series = {
            blk: [ns for _, ns in sorted(items, key=lambda kv: kv[0])]
            for blk, items in blk_map.items()
        }
        jit_warmup[cid] = analyze_jit_warmup(inv_series, bootstrap_iters=bootstrap_iters)

    # Attach jit_warmup to matching jit_iter cell summary entries.
    for c in cell_summaries:
        if c["kind"] == "jit_iter" and c["cell_id"] in jit_warmup:
            c["jit_warmup"] = jit_warmup[c["cell_id"]]

    # scale_funcs power-law scaling fit.
    scale_funcs_fit = fit_scale_funcs(cell_summaries)

    # 2D Pareto frontiers.
    pareto = compute_pareto_frontiers(cell_summaries)

    summary: dict[str, Any] = {
        "schema_version": 1,
        "campaign_id": manifest.get("campaign_id", campaign_dir.name),
        "recorded_at": manifest.get("recorded_at"),
        "git_rev": manifest.get("git_rev"),
        "machine": manifest.get("machine", {}),
        "config": manifest.get("config", {}),
        "toolchains": manifest.get("toolchains", {}),
        "n_raw_rows": len(raw_rows),
        "n_cells": len(cell_summaries),
        "aa_control": aa_control,
        "noise_dynamics": noise_dynamics,
        "ambiguity_summary": ambiguity_summary,
        "geomean_by_config": geomean_by_config,
        "geomean_compile_by_config": geomean_compile_by_config,
        "jit_warmup": jit_warmup,
        "scale_funcs_fit": scale_funcs_fit,
        "pareto": pareto,
        "cells": cell_summaries,
    }

    out_path = campaign_dir / "summary.json"
    out_path.write_text(json.dumps(summary, separators=(",", ":")) + "\n")
    return summary


def _print_table(summary: dict[str, Any]) -> None:
    m = summary.get("machine", {})
    aa = summary.get("aa_control", {})
    nd = summary.get("noise_dynamics", {})
    print(
        f"Campaign: {summary.get('campaign_id')}  "
        f"Machine: {m.get('slug', '?')} ({m.get('arch', '?')}, {m.get('env_class', '?')})"
    )
    print(
        f"A/A Control: {aa.get('verdict')} "
        f"(pairs={aa.get('n_pairs', 0)}, ratio={aa.get('aa_ratio')}, "
        f"half_width={aa.get('aa_half_width_pct')}%)"
    )
    print(
        f"Noise Dynamics: intra_cv={nd.get('median_intra_block_cv')} "
        f"inter_cv={nd.get('median_inter_block_cv')} "
        f"env_pad_eta2={nd.get('median_env_pad_eta2')} "
        f"drift_rho={nd.get('median_drift_spearman')}"
    )
    print()
    hdr = f"{'CELL':44} {'PHASE':12} {'N':>4} {'MEDIAN (MASKED)':>18} {'RATIO':>8} {'RSS MB':>8} {'ETA2':>6}"
    print(hdr)
    print("-" * len(hdr))
    for c in summary.get("cells", []):
        cid = c["cell_id"]
        if c.get("scale_n") is not None:
            cid = f"{cid}[N={c['scale_n']}]"
        ratio_s = f"{c['ratio']:.3f}x" if c.get("ratio") is not None else "-"
        rss_s = f"{c['peak_rss_mb']:.1f}" if c.get("peak_rss_mb") is not None else "-"
        eta_s = f"{c['env_pad_eta2']:.2f}" if c.get("env_pad_eta2") is not None else "-"
        print(
            f"{cid[:44]:44} {c['phase'][:12]:12} {c['n']:4d} "
            f"{c['display_ms']:>18} {ratio_s:>8} {rss_s:>8} {eta_s:>6}"
        )


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description="Compute statistical summary for a benchmark campaign.")
    ap.add_argument("campaign_dir", type=Path, help="Path to campaign directory with manifest.json & raw.jsonl")
    ap.add_argument("--bootstrap-iters", type=int, default=2000)
    ap.add_argument(
        "--baseline",
        default=",".join(DEFAULT_BASELINE_PREF),
        help="Comma-separated baseline preference order (lang:backend:profile)",
    )
    ap.add_argument("--print-json", action="store_true", help="Print full summary JSON to stdout")
    args = ap.parse_args(argv)

    pref = tuple(x.strip() for x in args.baseline.split(",") if x.strip()) or DEFAULT_BASELINE_PREF
    summary = summarize_campaign(args.campaign_dir, bootstrap_iters=args.bootstrap_iters, baseline_pref=pref)
    if args.print_json:
        print(json.dumps(summary, indent=2))
    else:
        _print_table(summary)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
