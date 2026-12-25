#!/usr/bin/env python
"""Self-improving proof-discovery policy evolution on real Disp repository modules.

Keeps `core/kernel.disp` (`check_cert`) 100% fixed and independent, evolving only
declarative untrusted `ProofPolicy` schedules (`<stages>|<share_mode>|<extra_mode>`).
Enforces disjoint 2-fold training, 100% kernel admissibility, alternating AB/BA
held-out and unseen-domain shift gates, explicit rollback/stop checks, honest
discovery-cost payback accounting, and verified-experiments/hour measurement.
"""

from __future__ import annotations

import argparse
from concurrent.futures import ThreadPoolExecutor
import json
from pathlib import Path
import sys
from time import perf_counter_ns

sys.path.insert(0, str(Path(__file__).resolve().parents[3] / "scripts"))
from perf import sha256_file
from proof_bench import DISP, ROOT, eval_cohort, eval_warm_single_change

BASELINE_POLICY = "full|auto|default"

# Strictly disjoint real-repository checked `.disp` cohorts (zero file overlap).
COHORTS = {
    "fold0": [
        "lib/wire/rt_fork.disp",
        "lib/wire/sym_bool.disp",
        "lib/wire/graph.disp",
        "lib/nat.opt.disp",
    ],
    "fold1": [
        "lib/wire/word_laws.disp",
        "lib/eq.disp",
        "lib/data.disp",
        "lib/cert.disp",
    ],
    "heldout": [
        "lib/wire/bit_expr.disp",
        "lib/wire/bit_laws.disp",
        "lib/wire/bit_cong.disp",
        "lib/transport.disp",
        "lib/traits/algebra.disp",
    ],
    "shift": [
        "lib/cubical.disp",
        "lib/x86/verify_laws.disp",
        "lib/gpu/proofs.disp",
        "lib/worlds.disp",
        "lib/resources.disp",
        "lib/guarded.disp",
    ],
}

_all_cohort_mods = [m for ms in COHORTS.values() for m in ms]
assert len(_all_cohort_mods) == len(set(_all_cohort_mods)), "Cohorts must be strictly disjoint"


def gen1_candidates() -> list[str]:
    """Generation 1: diverse single-stage scopes, fuel caps, share & extra modes."""
    return [
        "direct:0:1024,full|auto|stage_first",
        "closure1:0:1024,full|auto|stage_first",
        "closure:0:512,full|auto|stage_first",
        "closure:0:1024,full|auto|stage_first",
        "closure:0:2048,full|auto|stage_first",
        "closure:0:4096,full|auto|stage_first",
        "local:0:2048,full|auto|stage_first",
        "mod:0:2048,full|auto|stage_first",
        "eq:0:1024,full|auto|stage_first",
        "closure:0:2048,full|auto|leaf_first",
        "closure:0:2048,full|noshare|stage_first",
        "closure:0:2048,full|full_share|stage_first",
    ]


def gen2_mutations(top_gen1: list[str]) -> list[str]:
    """Generation 2: multi-stage cascades + depth-cap refinement around Gen-1 survivors."""
    cands = [
        "direct:0:512,closure:0:2048,full|auto|stage_first",
        "direct:0:512,closure:0:4096,full|auto|stage_first",
        "closure:0:1024,mod:0:2048,full|auto|stage_first",
        "closure:0:2048,mod:0:4096,full|auto|stage_first",
        "direct:0:512,local:0:2048,full|auto|stage_first",
        "closure1:0:512,closure:0:4096,full|auto|stage_first",
    ]
    for pol in top_gen1[:2]:
        stages_s, share, extra = pol.split("|")
        scope = stages_s.split(",")[0].split(":")[0]
        for dcap in (5, 6):
            cands.append(f"{scope}:{dcap}:2048,full|{share}|{extra}")
    seen, out = set(top_gen1), []
    for c in cands:
        if c not in seen:
            seen.add(c)
            out.append(c)
    return out[:8]


def gen3_mutations(champion: str) -> list[str]:
    """Generation 3: fine local neighborhood around Gen-2 champion + deliberate bad control."""
    stages_s, share, extra = champion.split("|")
    stages = stages_s.split(",")
    cands = []
    for idx, st in enumerate(stages):
        parts = st.split(":")
        scope = parts[0]
        if scope == "full":
            continue
        dcap = int(parts[1]) if len(parts) > 1 and parts[1] else 0
        fcap = int(parts[2]) if len(parts) > 2 and parts[2] else 0
        for nf in (max(256, fcap // 2) if fcap else 1024, min(8192, fcap * 2) if fcap else 4096):
            if nf != fcap:
                ns = list(stages)
                ns[idx] = f"{scope}:{dcap}:{nf}"
                cands.append(f"{','.join(ns)}|{share}|{extra}")
    for ex in ("default", "stage_first", "leaf_first"):
        if ex != extra:
            cands.append(f"{stages_s}|{share}|{ex}")
    # Explicit regressive control to verify rollback/rejection fires cleanly.
    bad_control = "direct:0:0,closure:0:0,full|noshare|default"
    seen, out = {champion}, []
    for c in cands[:5] + [bad_control]:
        if c not in seen:
            seen.add(c)
            out.append(c)
    return out


def same_admissibility(base: dict, cand: dict) -> bool:
    if not cand["ok"] or not base["ok"]:
        return False
    if cand["decls"] != base["decls"] or cand["target_decls"] != base["target_decls"]:
        return False
    for bm, cm in zip(base["modules"], cand["modules"]):
        if not cm["ok"] or cm["decls"] != bm["decls"] or cm["tests_passed"] != bm["tests_passed"]:
            return False
    return True


def run_ab_ba(disp: Path, baseline: str, champion: str, cohort_name: str, modules: list[str],
              req_timeout_s: int, mod_cache: bool = True, cache_dir: Path | None = None) -> dict:
    """Alternating AB / BA paired comparison to cancel thermal or cache ordering bias."""
    print(f"[AB/BA] {cohort_name}: running A(base) -> B(champ) -> B(champ) -> A(base)", flush=True)
    if mod_cache:
        for policy in dict.fromkeys((baseline, champion)):
            eval_cohort(disp, policy, cohort_name, modules, req_timeout_s=req_timeout_s,
                        mod_cache=True, cache_dir=cache_dir)
    ab_a = eval_cohort(disp, baseline, cohort_name, modules, req_timeout_s=req_timeout_s, mod_cache=mod_cache, cache_dir=cache_dir)
    ab_b = eval_cohort(disp, champion, cohort_name, modules, req_timeout_s=req_timeout_s, mod_cache=mod_cache, cache_dir=cache_dir)
    ba_b = eval_cohort(disp, champion, cohort_name, modules, req_timeout_s=req_timeout_s, mod_cache=mod_cache, cache_dir=cache_dir)
    ba_a = eval_cohort(disp, baseline, cohort_name, modules, req_timeout_s=req_timeout_s, mod_cache=mod_cache, cache_dir=cache_dir)
    base_ok = ab_a["ok"] and ba_a["ok"]
    champ_ok = ab_b["ok"] and ba_b["ok"]
    admiss_ok = (
        base_ok and champ_ok
        and same_admissibility(ab_a, ab_b)
        and same_admissibility(ab_a, ba_b)
        and same_admissibility(ab_a, ba_a)
    )
    both_ok = base_ok and champ_ok
    base_mean = (ab_a["wall_s"] + ba_a["wall_s"]) / 2.0 if base_ok else None
    champ_mean = (ab_b["wall_s"] + ba_b["wall_s"]) / 2.0 if champ_ok else None
    ab_wins = both_ok and ab_b["wall_s"] < ab_a["wall_s"]
    ba_wins = both_ok and ba_b["wall_s"] < ba_a["wall_s"]
    saved_s = round(base_mean - champ_mean, 4) if (base_mean is not None and champ_mean is not None) else None
    speedup = round(base_mean / champ_mean, 4) if (base_mean is not None and champ_mean is not None and champ_mean > 0) else None
    print(
        f"[AB/BA] {cohort_name}: base_ok={base_ok} champ_ok={champ_ok} "
        f"AB {ab_a['wall_s']:.2f}s->{ab_b['wall_s']:.2f}s, "
        f"BA {ba_a['wall_s']:.2f}s->{ba_b['wall_s']:.2f}s, "
        f"speedup={f'{speedup:.3f}x' if speedup is not None else 'n/a'}, admiss={admiss_ok}",
        flush=True,
    )
    return {
        "cohort": cohort_name,
        "base_ok": base_ok,
        "champ_ok": champ_ok,
        "admissibility_ok": admiss_ok,
        "ab_base_s": ab_a["wall_s"],
        "ab_champ_s": ab_b["wall_s"],
        "ba_champ_s": ba_b["wall_s"],
        "ba_base_s": ba_a["wall_s"],
        "base_mean_s": round(base_mean, 4) if base_mean is not None else None,
        "champ_mean_s": round(champ_mean, 4) if champ_mean is not None else None,
        "saved_s": saved_s,
        "speedup": speedup,
        "wins_ab": ab_wins,
        "wins_ba": ba_wins,
        "wins_both": admiss_ok and ab_wins and ba_wins,
        "base_search_ms": round((ab_a["search_ms"] + ba_a["search_ms"]) / 2.0, 2),
        "champ_search_ms": round((ab_b["search_ms"] + ba_b["search_ms"]) / 2.0, 2),
        "base_check_ms": round((ab_a["check_ms"] + ba_a["check_ms"]) / 2.0, 2),
        "champ_check_ms": round((ab_b["check_ms"] + ba_b["check_ms"]) / 2.0, 2),
        "champ_stages": ab_b["stages"],
        "decls": ab_a["decls"],
    }


def run_smoke(disp: Path, policy: str, req_timeout_s: int, mod_cache: bool = True, cache_dir: Path | None = None) -> dict:
    out = {}
    for name, mods in COHORTS.items():
        r = eval_cohort(disp, policy, name, mods, req_timeout_s=req_timeout_s, mod_cache=mod_cache, cache_dir=cache_dir)
        print(
            f"[SMOKE] {name:8s} ok={r['ok']} wall={r['wall_s']:.2f}s decls={r['decls']} "
            f"search={r['search_ms']:.0f}ms check={r['check_ms']:.0f}ms extra={r['extra_ms']:.0f}ms err={r['error']}",
            flush=True,
        )
        out[name] = r
    return out


def train_fold(disp, policy, name, req_timeout_s, mod_cache, cache_dir):
    """Each proof policy has its own disk cache. Charge priming to discovery."""
    def run():
        return eval_cohort(disp, policy, name, COHORTS[name], req_timeout_s=req_timeout_s,
                           mod_cache=mod_cache, cache_dir=cache_dir)
    first = run()
    if not mod_cache or not first["ok"]:
        return dict(first, prewarm_s=0.0)
    return dict(run(), prewarm_s=first["wall_s"])


def run_evolution(disp: Path, req_timeout_s: int, stop_delta_pct: float = 1.0, jobs: int = 2,
                  mod_cache: bool = True, cache_dir: Path | None = None) -> dict:
    prewarm_wall_s = 0.0
    disc_t0 = perf_counter_ns()
    disc_cpu_s = 0.0
    kernel_sha = sha256_file(ROOT / "core/kernel.disp")
    lock_sha = sha256_file(ROOT / "core/kernel.lock.json")

    print(f"[GEN 0] Baseline {BASELINE_POLICY} on fold0 and fold1 (jobs={jobs}, mod_cache={mod_cache})", flush=True)
    base_f0 = train_fold(disp, BASELINE_POLICY, "fold0", req_timeout_s, mod_cache, cache_dir)
    base_f1 = train_fold(disp, BASELINE_POLICY, "fold1", req_timeout_s, mod_cache, cache_dir)
    prewarm_wall_s += base_f0["prewarm_s"] + base_f1["prewarm_s"]
    disc_cpu_s += base_f0["wall_s"] + base_f1["wall_s"]
    if not (base_f0["ok"] and base_f1["ok"]):
        raise RuntimeError(f"Baseline failed: fold0={base_f0['error']}, fold1={base_f1['error']}")
    base_train_s = base_f0["wall_s"] + base_f1["wall_s"]
    print(
        f"[GEN 0] base fold0={base_f0['wall_s']:.2f}s (decls={base_f0['decls']}), "
        f"fold1={base_f1['wall_s']:.2f}s (decls={base_f1['decls']}), total={base_train_s:.2f}s",
        flush=True,
    )

    incumbent = BASELINE_POLICY
    inc_f0, inc_f1 = base_f0["wall_s"], base_f1["wall_s"]
    inc_total = base_train_s
    generations = []
    rollbacks = []
    stopped_early = False

    def eval_gen(gen_idx: int, candidates: list[str]) -> tuple[list[dict], bool]:
        nonlocal incumbent, inc_f0, inc_f1, inc_total, disc_cpu_s, prewarm_wall_s
        records = []
        gen_start_inc = inc_total
        # Evaluate fold0 across candidates (optionally in parallel with max 2 workers).
        if jobs > 1 and len(candidates) > 1:
            with ThreadPoolExecutor(max_workers=jobs) as pool:
                f0_results = list(pool.map(
                    lambda pol: train_fold(disp, pol, "fold0", req_timeout_s, mod_cache, cache_dir),
                    candidates,
                ))
        else:
            f0_results = [train_fold(disp, pol, "fold0", req_timeout_s, mod_cache, cache_dir) for pol in candidates]

        # Rank admissible fold0 improvers and check top candidates on fold1 sequentially for clean timing.
        scored = []
        for pol, r0 in zip(candidates, f0_results):
            prewarm_wall_s += r0["prewarm_s"]
            disc_cpu_s += r0["wall_s"]
            ad0 = same_admissibility(base_f0, r0)
            scored.append((pol, r0, ad0))

        # Keep up to top 4 fold0 winners (beating baseline fold0 and within 10% of current best fold0) for fold1 check.
        admissible_f0 = sorted([x for x in scored if x[2] and x[1]["wall_s"] < base_f0["wall_s"]], key=lambda x: x[1]["wall_s"])
        best_f0_this_gen = admissible_f0[0][1]["wall_s"] if admissible_f0 else inc_f0
        promote_f1_set = {
            pol for pol, r0, _ in admissible_f0[:4]
            if r0["wall_s"] <= min(inc_f0, best_f0_this_gen) * 1.12
        }

        for pol, r0, ad0 in scored:
            rec = {
                "policy": pol,
                "fold0_s": r0["wall_s"],
                "fold0_ok": ad0,
                "fold0_search_ms": r0["search_ms"],
                "fold0_check_ms": r0["check_ms"],
                "fold0_extra_ms": r0["extra_ms"],
                "fold0_stages": r0["stages"],
                "fold1_s": None,
                "fold1_ok": None,
                "train_total_s": None,
                "decision": "rejected_fold0",
            }
            if pol in promote_f1_set:
                r1 = train_fold(disp, pol, "fold1", req_timeout_s, mod_cache, cache_dir)
                prewarm_wall_s += r1["prewarm_s"]
                disc_cpu_s += r1["wall_s"]
                ad1 = same_admissibility(base_f1, r1)
                rec["fold1_s"] = r1["wall_s"]
                rec["fold1_ok"] = ad1
                rec["fold1_search_ms"] = r1["search_ms"]
                rec["fold1_check_ms"] = r1["check_ms"]
                rec["fold1_extra_ms"] = r1["extra_ms"]
                rec["fold1_stages"] = r1["stages"]
                tot = r0["wall_s"] + r1["wall_s"]
                rec["train_total_s"] = round(tot, 4)
                # Strict 2-fold gate: must beat baseline on BOTH folds AND beat incumbent total!
                if ad1 and r0["wall_s"] < base_f0["wall_s"] and r1["wall_s"] < base_f1["wall_s"] and tot < inc_total:
                    incumbent = pol
                    inc_f0 = r0["wall_s"]
                    inc_f1 = r1["wall_s"]
                    inc_total = tot
                    rec["decision"] = "promoted_incumbent"
                else:
                    rec["decision"] = "rolled_back_2fold"
                    rollbacks.append({"gen": gen_idx, "policy": pol, "reason": rec["decision"],
                                      "fold0_s": r0["wall_s"], "fold1_s": r1["wall_s"]})
            else:
                reason = "admissibility_fail" if not ad0 else "slower_fold0"
                rec["decision"] = f"rolled_back_{reason}"
                rollbacks.append({"gen": gen_idx, "policy": pol, "reason": reason, "fold0_s": r0["wall_s"]})
            print(
                f"[GEN {gen_idx}] {pol:48s} f0={rec['fold0_s']:6.2f}s "
                f"f1={str(round(rec['fold1_s'],2)) if rec['fold1_s'] is not None else '-':>6s}s -> {rec['decision']}",
                flush=True,
            )
            records.append(rec)
        gain_pct = 100.0 * (gen_start_inc - inc_total) / gen_start_inc if gen_start_inc > 0 else 0.0
        generations.append({
            "gen": gen_idx,
            "candidates": records,
            "incumbent_after": incumbent,
            "incumbent_train_s": round(inc_total, 4),
            "gen_gain_pct": round(gain_pct, 2),
        })
        return records, gain_pct < stop_delta_pct

    # Generation 1
    g1_recs, _ = eval_gen(1, gen1_candidates())
    ranked_g1 = sorted(
        [r for r in g1_recs if r["fold0_ok"]],
        key=lambda r: r["train_total_s"] if r["train_total_s"] is not None else r["fold0_s"] * 2.5,
    )
    top_g1 = [r["policy"] for r in ranked_g1[:4]]

    # Generation 2
    _, stop_g2 = eval_gen(2, gen2_mutations(top_g1))

    # Generation 3 (always run to verify fine local refinement + explicit bad-control rollback)
    _, stop_g3 = eval_gen(3, gen3_mutations(incumbent))
    stopped_early = stop_g2 or stop_g3

    disc_cpu_s += prewarm_wall_s
    discovery_wall_s = (perf_counter_ns() - disc_t0) / 1e9
    print(
        f"[EVOLVE] Discovery done in {discovery_wall_s:.1f}s. Champion: {incumbent} "
        f"(train {base_train_s:.2f}s -> {inc_total:.2f}s, {base_train_s/inc_total:.3f}x)",
        flush=True,
    )

    # Held-out & unseen-domain shift alternating AB/BA gates
    heldout_ab = run_ab_ba(disp, BASELINE_POLICY, incumbent, "heldout", COHORTS["heldout"], req_timeout_s, mod_cache=mod_cache, cache_dir=cache_dir)
    shift_ab = run_ab_ba(disp, BASELINE_POLICY, incumbent, "shift", COHORTS["shift"], req_timeout_s, mod_cache=mod_cache, cache_dir=cache_dir)

    # Warm incremental single-proof throughput (AB/BA)
    print("[WARM] Measuring verified experiments/hour (AB/BA warm single-proof sessions)", flush=True)
    w_ab_a = eval_warm_single_change(disp, BASELINE_POLICY, req_timeout_s, mod_cache=mod_cache, cache_dir=cache_dir)
    w_ab_b = eval_warm_single_change(disp, incumbent, req_timeout_s, mod_cache=mod_cache, cache_dir=cache_dir)
    w_ba_b = eval_warm_single_change(disp, incumbent, req_timeout_s, mod_cache=mod_cache, cache_dir=cache_dir)
    w_ba_a = eval_warm_single_change(disp, BASELINE_POLICY, req_timeout_s, mod_cache=mod_cache, cache_dir=cache_dir)
    fresh_all_ok = (not mod_cache) or all(r.get("fresh_disk_cache_ok", False) for r in (w_ab_a, w_ab_b, w_ba_b, w_ba_a))
    warm_admiss = (
        w_ab_a["ok"] and w_ab_b["ok"] and w_ba_b["ok"] and w_ba_a["ok"]
        and fresh_all_ok
        and w_ab_a["decls"] == w_ab_b["decls"] == w_ba_b["decls"] == w_ba_a["decls"]
    )
    if warm_admiss:
        warm_base_s = (w_ab_a["mean_single_proof_s"] + w_ba_a["mean_single_proof_s"]) / 2.0
        warm_champ_s = (w_ab_b["mean_single_proof_s"] + w_ba_b["mean_single_proof_s"]) / 2.0
        warm_base_eph = round(3600.0 / warm_base_s, 1) if warm_base_s > 0 else None
        warm_champ_eph = round(3600.0 / warm_champ_s, 1) if warm_champ_s > 0 else None
        warm_speedup = round(warm_base_s / warm_champ_s, 4) if warm_champ_s > 0 else None
        if mod_cache:
            fresh_base_s = (w_ab_a["fresh_disk_cache_mean_s"] + w_ba_a["fresh_disk_cache_mean_s"]) / 2.0
            fresh_champ_s = (w_ab_b["fresh_disk_cache_mean_s"] + w_ba_b["fresh_disk_cache_mean_s"]) / 2.0
            fresh_base_eph = round(3600.0 / fresh_base_s, 1) if fresh_base_s > 0 else None
            fresh_champ_eph = round(3600.0 / fresh_champ_s, 1) if fresh_champ_s > 0 else None
        else:
            fresh_base_s = fresh_champ_s = fresh_base_eph = fresh_champ_eph = None
        print(
            f"[WARM] Single-proof mean: {warm_base_s:.3f}s ({warm_base_eph} exp/hr) -> "
            f"{warm_champ_s:.3f}s ({warm_champ_eph} exp/hr) "
            f"({f'{warm_speedup:.3f}x' if warm_speedup is not None else 'n/a'}), "
            f"fresh-disk: {f'{fresh_base_s:.3f}s ({fresh_base_eph}/hr)' if fresh_base_s is not None else 'n/a'} -> "
            f"{f'{fresh_champ_s:.3f}s ({fresh_champ_eph}/hr)' if fresh_champ_s is not None else 'n/a'}, "
            f"admiss={warm_admiss}",
            flush=True,
        )
    else:
        warm_base_s = warm_champ_s = warm_base_eph = warm_champ_eph = warm_speedup = None
        fresh_base_s = fresh_champ_s = fresh_base_eph = fresh_champ_eph = None
        print(f"[WARM] Single-proof comparison failed admissibility (admiss={warm_admiss})", flush=True)

    # Strict promotion decision
    shift_no_regress = (
        shift_ab["admissibility_ok"]
        and shift_ab["base_mean_s"] is not None
        and shift_ab["champ_mean_s"] is not None
        and shift_ab["champ_mean_s"] <= shift_ab["base_mean_s"] * 1.02
    )
    promote = (
        incumbent != BASELINE_POLICY
        and heldout_ab["wins_both"]
        and shift_no_regress
        and warm_admiss
    )
    # Honest discovery-cost payback accounting across full 4-cohort repo sweep
    if heldout_ab["saved_s"] is not None and shift_ab["saved_s"] is not None:
        saved_per_sweep_s = (base_train_s - inc_total) + heldout_ab["saved_s"] + shift_ab["saved_s"]
        payback_sweeps = round(disc_cpu_s / saved_per_sweep_s, 1) if saved_per_sweep_s > 0 else None
    else:
        saved_per_sweep_s = None
        payback_sweeps = None
    saved_per_warm_s = (warm_base_s - warm_champ_s) if (warm_base_s is not None and warm_champ_s is not None) else None
    payback_warm_exps = round(disc_cpu_s / saved_per_warm_s, 1) if (saved_per_warm_s is not None and saved_per_warm_s > 0) else None

    return {
        "kernel_disp_sha256": kernel_sha,
        "kernel_lock_sha256": lock_sha,
        "baseline_policy": BASELINE_POLICY,
        "champion_policy": incumbent,
        "promote": promote,
        "stopped_early": stopped_early,
        "rollbacks_count": len(rollbacks),
        "rollbacks": rollbacks,
        "mod_cache": mod_cache,
        "prewarm_wall_s": prewarm_wall_s,
        "discovery_wall_s": round(discovery_wall_s, 2),
        "discovery_cpu_equiv_s": round(disc_cpu_s, 2),
        "train_baseline": {"fold0_s": base_f0["wall_s"], "fold1_s": base_f1["wall_s"], "total_s": round(base_train_s, 4)},
        "train_champion": {"fold0_s": inc_f0, "fold1_s": inc_f1, "total_s": round(inc_total, 4),
                           "speedup": round(base_train_s / inc_total, 4)},
        "generations": generations,
        "heldout_ab_ba": heldout_ab,
        "shift_ab_ba": shift_ab,
        "warm_single_proof": {
            "admissibility_ok": warm_admiss,
            "base_mean_s": round(warm_base_s, 4) if warm_base_s is not None else None,
            "champ_mean_s": round(warm_champ_s, 4) if warm_champ_s is not None else None,
            "base_experiments_per_hour": warm_base_eph,
            "champ_experiments_per_hour": warm_champ_eph,
            "speedup": warm_speedup,
            "fresh_base_mean_s": round(fresh_base_s, 4) if fresh_base_s is not None else None,
            "fresh_champ_mean_s": round(fresh_champ_s, 4) if fresh_champ_s is not None else None,
            "fresh_base_experiments_per_hour": fresh_base_eph,
            "fresh_champ_experiments_per_hour": fresh_champ_eph,
            "ab_base_preload_s": w_ab_a["preload_wall_s"],
            "ab_champ_preload_s": w_ab_b["preload_wall_s"],
            "runs": {"ab_a": w_ab_a, "ab_b": w_ab_b, "ba_b": w_ba_b, "ba_a": w_ba_a},
        },
        "payback": {
            "discovery_wall_s": round(discovery_wall_s, 2),
            "discovery_cpu_equiv_s": round(disc_cpu_s, 2),
            "saved_per_4cohort_sweep_s": round(saved_per_sweep_s, 2) if saved_per_sweep_s is not None else None,
            "payback_4cohort_sweeps_cpu_equiv": payback_sweeps,
            "saved_per_warm_experiment_s": round(saved_per_warm_s, 4) if saved_per_warm_s is not None else None,
            "payback_warm_experiments_cpu_equiv": payback_warm_exps,
        },
    }


def main() -> None:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--disp", type=Path, default=DISP)
    ap.add_argument("--mode", choices=("smoke", "evolve", "eval", "warm"), default="evolve")
    ap.add_argument("--policy", default=BASELINE_POLICY)
    ap.add_argument("--cohort", choices=tuple(COHORTS.keys()), default="fold0")
    ap.add_argument("--timeout-s", type=int, default=180)
    ap.add_argument("--jobs", type=int, default=2, help="parallel fold0 workers during training (AB/BA is always sequential)")
    ap.add_argument("--cold-imports", action="store_true", help="disable persistent on-disk verified-module cache (DISP_MOD_CACHE=0)")
    ap.add_argument("--cache-dir", type=Path, help="override persistent module cache directory (DISP_MOD_CACHE_DIR)")
    ap.add_argument("--out", type=Path)
    args = ap.parse_args()
    mod_cache = not args.cold_imports

    if args.mode == "smoke":
        res = run_smoke(args.disp, args.policy, args.timeout_s, mod_cache=mod_cache, cache_dir=args.cache_dir)
    elif args.mode == "eval":
        res = eval_cohort(args.disp, args.policy, args.cohort, COHORTS[args.cohort],
                          req_timeout_s=args.timeout_s, mod_cache=mod_cache, cache_dir=args.cache_dir)
    elif args.mode == "warm":
        res = eval_warm_single_change(args.disp, args.policy, req_timeout_s=args.timeout_s,
                                      mod_cache=mod_cache, cache_dir=args.cache_dir)
    else:
        res = run_evolution(args.disp, args.timeout_s, jobs=args.jobs, mod_cache=mod_cache, cache_dir=args.cache_dir)

    txt = json.dumps(res, indent=2)
    if args.out:
        args.out.parent.mkdir(parents=True, exist_ok=True)
        args.out.write_text(txt + "\n")
        print(f"WROTE {args.out}", flush=True)
    else:
        print(txt)


if __name__ == "__main__":
    main()
