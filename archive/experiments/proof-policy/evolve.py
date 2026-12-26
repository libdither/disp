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
from collections import Counter
from concurrent.futures import ThreadPoolExecutor
from contextlib import contextmanager
import json
import os
from pathlib import Path
import sys
import threading
from time import perf_counter_ns

sys.path.insert(0, str(Path(__file__).resolve().parents[3] / "scripts"))
from perf import sha256_file
import proof_bench
from proof_bench import DISP, EDIT_POINTS, ROOT, VerifySession, profile_request

BASELINE_POLICY = "full|auto|default"
DEFAULT_MEM_MAX = os.environ.get("DISP_MEM_MAX") or "2500M"
DEFAULT_SWAP_MAX = os.environ.get("DISP_SWAP_MAX") or "256M"
_PROOF_BENCH_LOCK = threading.Lock()
TIGHT_FUEL_GRID = (64, 128, 192, 256, 320, 384, 448, 512, 640, 768)

# Strictly disjoint real-repository checked `.disp` cohorts:
# - zero file overlap across cohorts
# - zero overlap with `scripts/proof_bench.py` `EDIT_POINTS`
# - zero cross-split overlap against `bench/rsi-manifest.json`
COHORTS = {
    "fold0": [
        "lib/wire/rt_fork.disp",
        "lib/wire/sym_bool.disp",
        "lib/wire/graph.disp",
        "lib/nat.opt.disp",
    ],
    "fold1": [
        "lib/wire/rev.disp",
        "lib/search/scorer.disp",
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
        "lib/x86/proofs.disp",
        "lib/gpu/proofs.disp",
        "lib/worlds.disp",
        "lib/resources.disp",
        "lib/presheaf.disp",
    ],
}


def _norm_repo_path(rel_or_abs: str) -> Path:
    p = Path(rel_or_abs)
    return (p if p.is_absolute() else (ROOT / p)).resolve()


def validate_cohorts(
    cohorts: dict[str, list[str]] | None = None,
    manifest_path: Path | None = None,
    edit_points: dict[str, object] | None = None,
) -> None:
    cohorts = COHORTS if cohorts is None else cohorts
    manifest_path = (ROOT / "bench/rsi-manifest.json") if manifest_path is None else manifest_path
    edit_points = EDIT_POINTS if edit_points is None else edit_points

    raw_mods = [m for ms in cohorts.values() for m in ms]
    norm_mods = [_norm_repo_path(m) for m in raw_mods]
    if len(norm_mods) != len(set(norm_mods)):
        dups = sorted(str(p) for p, cnt in Counter(norm_mods).items() if cnt > 1)
        raise ValueError(f"Cohorts must be strictly disjoint; duplicates: {dups}")
    for m, p in zip(raw_mods, norm_mods):
        if not p.is_file():
            raise ValueError(f"Missing cohort module: {m} ({p})")

    edit_norm = {_norm_repo_path(m) for m in edit_points.keys()}
    edit_overlap = set(norm_mods) & edit_norm
    if edit_overlap:
        raise ValueError(f"Cohorts overlap proof_bench EDIT_POINTS: {sorted(str(p) for p in edit_overlap)}")

    if not manifest_path.is_file():
        raise ValueError(f"Missing RSI split manifest required for cross-split validation: {manifest_path}")
    splits = json.loads(manifest_path.read_text(encoding="utf-8")).get("splits")
    if not isinstance(splits, dict):
        raise ValueError(f"Invalid RSI manifest (missing 'splits' object): {manifest_path}")
    manifest_norm = {
        name: {_norm_repo_path(m) for m in spec.get("modules", [])}
        for name, spec in splits.items()
        if isinstance(spec, dict)
    }
    cohort_groups = {
        "train": {_norm_repo_path(m) for m in cohorts.get("fold0", [])}
        | {_norm_repo_path(m) for m in cohorts.get("fold1", [])},
        "heldout": {_norm_repo_path(m) for m in cohorts.get("heldout", [])},
        "shift": {_norm_repo_path(m) for m in cohorts.get("shift", [])},
    }
    for split_name, mods_set in cohort_groups.items():
        other_manifest = set().union(*(ms for k, ms in manifest_norm.items() if k != split_name)) if manifest_norm else set()
        overlap = mods_set & other_manifest
        if overlap:
            raise ValueError(
                f"Cohort split '{split_name}' overlaps other manifest splits: {sorted(str(p) for p in overlap)}"
            )


validate_cohorts()


def eval_cohort_capped(disp: Path, policy: str, cohort_name: str, modules: list[str],
                       req_timeout_s: int = 240, session_timeout_s: int | None = None,
                       preload: list[str] | None = None, mod_cache: bool = True,
                       cache_dir: Path | None = None,
                       mem_max: str = DEFAULT_MEM_MAX, swap_max: str = DEFAULT_SWAP_MAX) -> dict:
    if session_timeout_s is None:
        n_reqs = max(1, len(modules) + len(preload or []))
        session_timeout_s = max(900, req_timeout_s * n_reqs + 60)
    t0 = perf_counter_ns()
    per_mod = []
    preload_res = []
    all_ok = True
    error = None
    peak_rss_mb = None
    sess = None
    try:
        with VerifySession(disp, policy=policy, req_timeout_s=req_timeout_s, session_timeout_s=session_timeout_s,
                           mod_cache=mod_cache, cache_dir=cache_dir, mem_max=mem_max, swap_max=swap_max) as sess:
            for p in (preload or []):
                r = profile_request(sess, p)
                preload_res.append(r)
                if not r["ok"]:
                    all_ok = False
                    error = f"preload {p}: {r.get('error')}"
                    break
            if all_ok:
                for m in modules:
                    r = profile_request(sess, m)
                    per_mod.append(r)
                    if not r["ok"]:
                        all_ok = False
                        error = f"{m}: {r.get('error')}"
                        break
    except (OSError, RuntimeError, ValueError) as exc:
        all_ok = False
        error = str(exc)
    finally:
        if sess is not None:
            peak_rss_mb = sess.peak_rss_mb

    total_wall_s = (perf_counter_ns() - t0) / 1e9
    target_wall_s = sum(r["wall_s"] for r in per_mod)
    stages = Counter()
    for r in per_mod:
        stages.update(r.get("stages", {}))
    return {
        "cohort": cohort_name,
        "policy": policy,
        "ok": all_ok,
        "error": error,
        "wall_s": round(target_wall_s if preload else total_wall_s, 4),
        "session_wall_s": round(total_wall_s, 4),
        "preload_wall_s": round(sum(r["wall_s"] for r in preload_res), 4),
        "peak_rss_mb": peak_rss_mb,
        "host_load1": round(os.getloadavg()[0], 2),
        "decls": sum(r.get("decls", 0) for r in per_mod),
        "target_decls": sum(r.get("target_decls", 0) for r in per_mod),
        "search_ms": round(sum(r.get("search_ms", 0.0) for r in per_mod), 2),
        "check_ms": round(sum(r.get("check_ms", 0.0) for r in per_mod), 2),
        "extra_ms": round(sum(r.get("extra_ms", 0.0) for r in per_mod), 2),
        "stages": dict(stages),
        "modules": per_mod,
    }


class _CappedSubprocessProxy:
    """Module proxy around stdlib `subprocess` that injects DISP_MEM_MAX/DISP_SWAP_MAX without mutating stdlib."""

    def __init__(self, wrapped, mem_max: str, swap_max: str):
        self._wrapped = wrapped
        self._mem_max = mem_max
        self._swap_max = swap_max

    def run(self, *args, **kwargs):
        raw_env = kwargs.get("env")
        env = dict(os.environ) if raw_env is None else dict(raw_env)
        env["DISP_MEM_MAX"] = self._mem_max
        env["DISP_SWAP_MAX"] = self._swap_max
        kwargs["env"] = env
        return self._wrapped.run(*args, **kwargs)

    def __getattr__(self, name: str):
        return getattr(self._wrapped, name)


@contextmanager
def _capped_proof_bench(mem_max: str, swap_max: str):
    """Apply mem_max/swap_max caps inside proof_bench.eval_warm_single_change without editing proof_bench.py."""
    with _PROOF_BENCH_LOCK:
        orig_session = proof_bench.VerifySession
        orig_subprocess = proof_bench.subprocess

        class CappedVerifySession(orig_session):
            def __init__(self, *args, **kwargs):
                kwargs.setdefault("mem_max", mem_max)
                kwargs.setdefault("swap_max", swap_max)
                super().__init__(*args, **kwargs)

        proof_bench.VerifySession = CappedVerifySession
        proof_bench.subprocess = _CappedSubprocessProxy(orig_subprocess, mem_max, swap_max)
        try:
            yield
        finally:
            proof_bench.VerifySession = orig_session
            proof_bench.subprocess = orig_subprocess


def eval_warm_capped(disp: Path, policy: str, req_timeout_s: int = 240,
                     mod_cache: bool = True, cache_dir: Path | None = None,
                     mem_max: str = DEFAULT_MEM_MAX, swap_max: str = DEFAULT_SWAP_MAX) -> dict:
    with _capped_proof_bench(mem_max, swap_max):
        return proof_bench.eval_warm_single_change(
            disp, policy, req_timeout_s=req_timeout_s, mod_cache=mod_cache, cache_dir=cache_dir,
        )


def gen1_candidates() -> list[str]:
    """Generation 1: tight stage-1 fuel caps (128..512), diverse scopes, share & extra modes."""
    return [
        "direct:0:256,full|auto|stage_first",
        "closure1:0:256,full|auto|stage_first",
        "closure1:0:512,full|auto|stage_first",
        "closure:0:128,full|auto|stage_first",
        "closure:0:256,full|auto|stage_first",
        "closure:0:384,full|auto|stage_first",
        "closure:0:512,full|auto|stage_first",
        "closure:0:0,full|auto|stage_first",
        "local:0:256,full|auto|stage_first",
        "local:0:512,full|auto|stage_first",
        "eq:0:256,full|auto|stage_first",
        "closure:0:512,full|auto|leaf_first",
        "closure:0:512,full|full_share|stage_first",
        "full|auto|leaf_first",
    ]


def gen2_mutations(top_gen1: list[str]) -> list[str]:
    """Generation 2: tight multi-stage cascades + depth-cap refinement (no costly mod:0:2048 fallbacks)."""
    cands = [
        "direct:0:256,closure:0:384,full|auto|stage_first",
        "direct:0:256,closure:0:512,full|auto|stage_first",
        "closure1:0:256,closure:0:512,full|auto|stage_first",
        "closure:0:256,local:0:256,full|auto|stage_first",
        "closure:0:384,local:0:384,full|auto|stage_first",
        "closure:0:512,full|auto|default",
    ]
    for pol in top_gen1[:2]:
        stages_s, share, extra = pol.split("|")
        st0 = stages_s.split(",")[0].split(":")
        scope = st0[0]
        if scope == "full":
            continue
        raw_f = int(st0[2]) if len(st0) > 2 and st0[2] else 0
        fcap = 0 if raw_f == 0 else min(512, raw_f)
        for dcap in (3, 4):
            cands.append(f"{scope}:{dcap}:{fcap},full|{share}|{extra}")
    seen, out = set(top_gen1), []
    for c in cands:
        if c not in seen:
            seen.add(c)
            out.append(c)
    return out[:8]


def _fuel_neighbors(fcap: int) -> tuple[int, ...]:
    if fcap <= 0:
        return (384, 512)
    lo = [f for f in TIGHT_FUEL_GRID if f < fcap]
    hi = [f for f in TIGHT_FUEL_GRID if f > fcap]
    out = []
    if lo:
        out.append(lo[-1])
    if hi:
        out.append(hi[0])
    return tuple(out)


def gen3_mutations(champion: str) -> list[str]:
    """Generation 3: fine tight-fuel local neighborhood around Gen-2 champion + deliberate bad control."""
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
        for nf in _fuel_neighbors(fcap):
            if nf != fcap:
                ns = list(stages)
                ns[idx] = f"{scope}:{dcap}:{nf}"
                cands.append(f"{','.join(ns)}|{share}|{extra}")
        if dcap == 0:
            for nd in (4,):
                ns = list(stages)
                ns[idx] = f"{scope}:{nd}:{fcap}"
                cands.append(f"{','.join(ns)}|{share}|{extra}")
    for sh in ("auto", "full_share"):
        if sh != share:
            cands.append(f"{stages_s}|{sh}|{extra}")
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


def _max_peak_rss(runs: list[dict]) -> float | None:
    vals = [r["peak_rss_mb"] for r in runs if r.get("peak_rss_mb") is not None]
    return max(vals) if vals else None


def run_ab_ba(disp: Path, baseline: str, champion: str, cohort_name: str, modules: list[str],
              req_timeout_s: int, mod_cache: bool = True, cache_dir: Path | None = None,
              mem_max: str = DEFAULT_MEM_MAX, swap_max: str = DEFAULT_SWAP_MAX) -> dict:
    """Alternating AB / BA paired comparison to cancel thermal or cache ordering bias."""
    print(f"[AB/BA] {cohort_name}: running A(base) -> B(champ) -> B(champ) -> A(base)", flush=True)
    prime_fail: dict[str, dict] = {}
    if mod_cache:
        for policy in dict.fromkeys((baseline, champion)):
            pr = eval_cohort_capped(disp, policy, cohort_name, modules, req_timeout_s=req_timeout_s,
                                    mod_cache=True, cache_dir=cache_dir, mem_max=mem_max, swap_max=swap_max)
            if not pr["ok"]:
                prime_fail[policy] = pr
                print(f"[AB/BA] {cohort_name}: prime failed for {policy}: {pr['error']}", flush=True)
    ab_a = prime_fail[baseline] if baseline in prime_fail else eval_cohort_capped(
        disp, baseline, cohort_name, modules, req_timeout_s=req_timeout_s,
        mod_cache=mod_cache, cache_dir=cache_dir, mem_max=mem_max, swap_max=swap_max,
    )
    ab_b = prime_fail[champion] if champion in prime_fail else eval_cohort_capped(
        disp, champion, cohort_name, modules, req_timeout_s=req_timeout_s,
        mod_cache=mod_cache, cache_dir=cache_dir, mem_max=mem_max, swap_max=swap_max,
    )
    ba_b = prime_fail[champion] if champion in prime_fail else eval_cohort_capped(
        disp, champion, cohort_name, modules, req_timeout_s=req_timeout_s,
        mod_cache=mod_cache, cache_dir=cache_dir, mem_max=mem_max, swap_max=swap_max,
    )
    ba_a = prime_fail[baseline] if baseline in prime_fail else eval_cohort_capped(
        disp, baseline, cohort_name, modules, req_timeout_s=req_timeout_s,
        mod_cache=mod_cache, cache_dir=cache_dir, mem_max=mem_max, swap_max=swap_max,
    )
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
    per_module = []
    if admiss_ok:
        for bm1, cm1, cm2, bm2 in zip(ab_a["modules"], ab_b["modules"], ba_b["modules"], ba_a["modules"]):
            bm_s = (bm1["wall_s"] + bm2["wall_s"]) / 2.0
            cm_s = (cm1["wall_s"] + cm2["wall_s"]) / 2.0
            per_module.append({
                "path": bm1["path"],
                "decls": bm1["target_decls"],
                "base_mean_s": round(bm_s, 4),
                "champ_mean_s": round(cm_s, 4),
                "speedup": round(bm_s / cm_s, 4) if cm_s > 0 else None,
                "base_search_ms": round((bm1["search_ms"] + bm2["search_ms"]) / 2.0, 2),
                "champ_search_ms": round((cm1["search_ms"] + cm2["search_ms"]) / 2.0, 2),
            })
    return {
        "cohort": cohort_name,
        "base_ok": base_ok,
        "champ_ok": champ_ok,
        "admissibility_ok": admiss_ok,
        "ab_base_s": ab_a["wall_s"],
        "ab_champ_s": ab_b["wall_s"],
        "ba_champ_s": ba_b["wall_s"],
        "ba_base_s": ba_a["wall_s"],
        "host_loads": [ab_a["host_load1"], ab_b["host_load1"], ba_b["host_load1"], ba_a["host_load1"]],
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
        "peak_rss_mb": _max_peak_rss([ab_a, ab_b, ba_b, ba_a]),
        "decls": ab_a["decls"],
        "per_module": per_module,
    }


def run_smoke(disp: Path, policy: str, req_timeout_s: int, mod_cache: bool = True, cache_dir: Path | None = None,
              mem_max: str = DEFAULT_MEM_MAX, swap_max: str = DEFAULT_SWAP_MAX) -> dict:
    out = {}
    for name, mods in COHORTS.items():
        r = eval_cohort_capped(disp, policy, name, mods, req_timeout_s=req_timeout_s, mod_cache=mod_cache,
                               cache_dir=cache_dir, mem_max=mem_max, swap_max=swap_max)
        print(
            f"[SMOKE] {name:8s} ok={r['ok']} wall={r['wall_s']:.2f}s decls={r['decls']} "
            f"search={r['search_ms']:.0f}ms check={r['check_ms']:.0f}ms extra={r['extra_ms']:.0f}ms err={r['error']}",
            flush=True,
        )
        out[name] = r
    return out


def train_fold(disp, policy, name, req_timeout_s, mod_cache, cache_dir,
               mem_max: str = DEFAULT_MEM_MAX, swap_max: str = DEFAULT_SWAP_MAX):
    """Each proof policy has its own disk cache. Charge priming to discovery."""
    def run():
        return eval_cohort_capped(disp, policy, name, COHORTS[name], req_timeout_s=req_timeout_s,
                                  mod_cache=mod_cache, cache_dir=cache_dir, mem_max=mem_max, swap_max=swap_max)
    first = run()
    if not mod_cache or not first["ok"]:
        return dict(first, prewarm_s=0.0)
    return dict(run(), prewarm_s=first["wall_s"])


def run_evolution(disp: Path, req_timeout_s: int, stop_delta_pct: float = 1.0, jobs: int = 2,
                  mod_cache: bool = True, cache_dir: Path | None = None,
                  mem_max: str = DEFAULT_MEM_MAX, swap_max: str = DEFAULT_SWAP_MAX) -> dict:
    prewarm_wall_s = 0.0
    disc_t0 = perf_counter_ns()
    disc_cpu_s = 0.0
    kernel_sha = sha256_file(ROOT / "core/kernel.disp")
    lock_sha = sha256_file(ROOT / "core/kernel.lock.json")

    print(
        f"[GEN 0] Baseline {BASELINE_POLICY} on fold0 and fold1 "
        f"(jobs={jobs}, mod_cache={mod_cache}, mem_max={mem_max}, swap_max={swap_max})",
        flush=True,
    )
    base_f0 = train_fold(disp, BASELINE_POLICY, "fold0", req_timeout_s, mod_cache, cache_dir, mem_max, swap_max)
    base_f1 = train_fold(disp, BASELINE_POLICY, "fold1", req_timeout_s, mod_cache, cache_dir, mem_max, swap_max)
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
    inc_train_speedup = 1.0
    generations = []
    rollbacks = []
    stopped_early = False

    def measure_bracketed(fold_name: str, base_ref: dict, policies: list[str], chunk_size: int = 4) -> list[tuple[dict, float]]:
        """Measure warm policies sequentially, bracketed by local baseline runs to cancel host-load drift."""
        nonlocal disc_cpu_s
        if not policies:
            return []
        mods = COHORTS[fold_name]
        out: list[tuple[dict, float]] = []
        b_prev = eval_cohort_capped(disp, BASELINE_POLICY, fold_name, mods, req_timeout_s=req_timeout_s,
                                    mod_cache=mod_cache, cache_dir=cache_dir, mem_max=mem_max, swap_max=swap_max)
        disc_cpu_s += b_prev["wall_s"]
        if not same_admissibility(base_ref, b_prev):
            raise RuntimeError(
                f"Bracket baseline failed admissibility on {fold_name} before chunk 0: {b_prev.get('error')}"
            )
        for start in range(0, len(policies), chunk_size):
            chunk = policies[start:start + chunk_size]
            chunk_res = []
            for pol in chunk:
                r = eval_cohort_capped(disp, pol, fold_name, mods, req_timeout_s=req_timeout_s,
                                       mod_cache=mod_cache, cache_dir=cache_dir, mem_max=mem_max, swap_max=swap_max)
                disc_cpu_s += r["wall_s"]
                chunk_res.append(r)
            b_next = eval_cohort_capped(disp, BASELINE_POLICY, fold_name, mods, req_timeout_s=req_timeout_s,
                                        mod_cache=mod_cache, cache_dir=cache_dir, mem_max=mem_max, swap_max=swap_max)
            disc_cpu_s += b_next["wall_s"]
            if not same_admissibility(base_ref, b_next):
                raise RuntimeError(
                    f"Bracket baseline failed admissibility on {fold_name} after chunk {start}: {b_next.get('error')}"
                )
            n_c = len(chunk_res)
            for idx_c, r in enumerate(chunk_res):
                alpha = (idx_c + 1) / (n_c + 1)
                local_base = b_prev["wall_s"] * (1.0 - alpha) + b_next["wall_s"] * alpha
                out.append((r, local_base))
            b_prev = b_next
        return out

    def eval_gen(gen_idx: int, candidates: list[str]) -> tuple[list[dict], bool]:
        nonlocal incumbent, inc_f0, inc_f1, inc_total, inc_train_speedup, disc_cpu_s, prewarm_wall_s
        records = []
        gen_start_speedup = inc_train_speedup

        # Phase 1: prime each policy's persistent disk cache (optionally in parallel with max 2 workers).
        # Phase 2: measure warm fold0 SEQUENTIALLY, bracketed by fresh baseline runs to cancel load drift.
        failed_prime: dict[str, dict] = {}
        if mod_cache:
            def _prime(pol: str) -> tuple[str, dict]:
                r = eval_cohort_capped(disp, pol, "fold0", COHORTS["fold0"], req_timeout_s=req_timeout_s,
                                       mod_cache=True, cache_dir=cache_dir, mem_max=mem_max, swap_max=swap_max)
                print(f"[GEN {gen_idx} PRIME] {pol:48s} ok={r['ok']} wall={r['wall_s']:6.2f}s", flush=True)
                return pol, r
            if jobs > 1 and len(candidates) > 1:
                with ThreadPoolExecutor(max_workers=jobs) as pool:
                    primed = list(pool.map(_prime, candidates))
            else:
                primed = [_prime(pol) for pol in candidates]
            ok_pols = []
            for pol, first in primed:
                prewarm_wall_s += first["wall_s"]
                if first["ok"]:
                    ok_pols.append(pol)
                else:
                    failed_prime[pol] = first
            measured_ok = dict(zip(ok_pols, measure_bracketed("fold0", base_f0, ok_pols, chunk_size=2)))
        else:
            measured_ok = dict(zip(candidates, measure_bracketed("fold0", base_f0, candidates, chunk_size=2)))

        scored = []
        for pol in candidates:
            if pol in failed_prime:
                r0 = failed_prime[pol]
                local_b0 = base_f0["wall_s"]
                ad0 = False
                f0_sp = 0.0
            else:
                r0, local_b0 = measured_ok[pol]
                ad0 = same_admissibility(base_f0, r0)
                f0_sp = local_b0 / r0["wall_s"] if (ad0 and r0["wall_s"] > 0) else 0.0
            scored.append((pol, r0, local_b0, ad0, f0_sp))

        # Promote up to top 4 admissible fold0 winners beating their bracketed local baseline.
        admissible_f0 = sorted(
            [x for x in scored if x[3] and x[4] > 1.0],
            key=lambda x: x[4],
            reverse=True,
        )
        promote_f1_list = [pol for pol, _, _, _, _ in admissible_f0[:4]]
        promote_f1_set = set(promote_f1_list)

        # Prime & bracket-measure promoted candidates on fold1 sequentially.
        f1_measured: dict[str, tuple[dict, float]] = {}
        if promote_f1_list:
            ok_f1_pols = []
            for pol in promote_f1_list:
                if mod_cache:
                    p1 = eval_cohort_capped(disp, pol, "fold1", COHORTS["fold1"], req_timeout_s=req_timeout_s,
                                            mod_cache=True, cache_dir=cache_dir, mem_max=mem_max, swap_max=swap_max)
                    prewarm_wall_s += p1["wall_s"]
                    if not p1["ok"]:
                        f1_measured[pol] = (p1, base_f1["wall_s"])
                        continue
                ok_f1_pols.append(pol)
            for pol, pair in zip(ok_f1_pols, measure_bracketed("fold1", base_f1, ok_f1_pols, chunk_size=2)):
                f1_measured[pol] = pair

        for pol, r0, local_b0, ad0, f0_sp in scored:
            rec = {
                "policy": pol,
                "fold0_s": r0["wall_s"],
                "fold0_local_base_s": round(local_b0, 4),
                "fold0_speedup": round(f0_sp, 4),
                "fold0_ok": ad0,
                "fold0_peak_rss_mb": r0.get("peak_rss_mb"),
                "fold0_search_ms": r0["search_ms"],
                "fold0_check_ms": r0["check_ms"],
                "fold0_extra_ms": r0["extra_ms"],
                "fold0_stages": r0["stages"],
                "fold0_host_load1": r0.get("host_load1"),
                "fold1_s": None,
                "fold1_local_base_s": None,
                "fold1_speedup": None,
                "fold1_ok": None,
                "fold1_peak_rss_mb": None,
                "train_total_s": None,
                "train_speedup": None,
                "decision": "rejected_fold0",
            }
            if pol in promote_f1_set:
                r1, local_b1 = f1_measured[pol]
                ad1 = same_admissibility(base_f1, r1)
                f1_sp = local_b1 / r1["wall_s"] if (ad1 and r1["wall_s"] > 0) else 0.0
                tot = r0["wall_s"] + r1["wall_s"]
                local_tot_base = local_b0 + local_b1
                tot_sp = local_tot_base / tot if (ad1 and tot > 0) else 0.0
                rec["fold1_s"] = r1["wall_s"]
                rec["fold1_local_base_s"] = round(local_b1, 4)
                rec["fold1_speedup"] = round(f1_sp, 4)
                rec["fold1_ok"] = ad1
                rec["fold1_peak_rss_mb"] = r1.get("peak_rss_mb")
                rec["fold1_search_ms"] = r1["search_ms"]
                rec["fold1_check_ms"] = r1["check_ms"]
                rec["fold1_extra_ms"] = r1["extra_ms"]
                rec["fold1_stages"] = r1["stages"]
                rec["fold1_host_load1"] = r1.get("host_load1")
                rec["train_total_s"] = round(tot, 4)
                rec["train_speedup"] = round(tot_sp, 4)
                # Strict 2-fold gate: must beat local baseline on BOTH folds AND beat incumbent train speedup!
                # When replacing a non-baseline incumbent, confirm head-to-head on cached fold0+fold1 so
                # cross-generation host-load drift cannot falsely dethrone a stronger incumbent.
                beats_inc = ad1 and f0_sp > 1.0 and f1_sp > 1.0 and tot_sp > inc_train_speedup
                if beats_inc and incumbent != BASELINE_POLICY:
                    h_inc0 = eval_cohort_capped(disp, incumbent, "fold0", COHORTS["fold0"], req_timeout_s=req_timeout_s,
                                                mod_cache=mod_cache, cache_dir=cache_dir, mem_max=mem_max, swap_max=swap_max)
                    h_pol0 = eval_cohort_capped(disp, pol, "fold0", COHORTS["fold0"], req_timeout_s=req_timeout_s,
                                                mod_cache=mod_cache, cache_dir=cache_dir, mem_max=mem_max, swap_max=swap_max)
                    h_pol1 = eval_cohort_capped(disp, pol, "fold1", COHORTS["fold1"], req_timeout_s=req_timeout_s,
                                                mod_cache=mod_cache, cache_dir=cache_dir, mem_max=mem_max, swap_max=swap_max)
                    h_inc1 = eval_cohort_capped(disp, incumbent, "fold1", COHORTS["fold1"], req_timeout_s=req_timeout_s,
                                                mod_cache=mod_cache, cache_dir=cache_dir, mem_max=mem_max, swap_max=swap_max)
                    disc_cpu_s += h_inc0["wall_s"] + h_pol0["wall_s"] + h_pol1["wall_s"] + h_inc1["wall_s"]
                    h_inc_ok = same_admissibility(base_f0, h_inc0) and same_admissibility(base_f1, h_inc1)
                    h_cand_ok = same_admissibility(base_f0, h_pol0) and same_admissibility(base_f1, h_pol1)
                    h_inc_tot = h_inc0["wall_s"] + h_inc1["wall_s"]
                    h_pol_tot = h_pol0["wall_s"] + h_pol1["wall_s"]
                    rec["h2h_inc_ok"] = h_inc_ok
                    rec["h2h_cand_ok"] = h_cand_ok
                    rec["h2h_inc_total_s"] = round(h_inc_tot, 4)
                    rec["h2h_cand_total_s"] = round(h_pol_tot, 4)
                    beats_inc = h_inc_ok and h_cand_ok and h_pol_tot < h_inc_tot
                if beats_inc:
                    incumbent = pol
                    inc_f0 = r0["wall_s"]
                    inc_f1 = r1["wall_s"]
                    inc_total = tot
                    inc_train_speedup = tot_sp
                    rec["decision"] = "promoted_incumbent"
                else:
                    rec["decision"] = "rolled_back_2fold"
                    rollbacks.append({"gen": gen_idx, "policy": pol, "reason": rec["decision"],
                                      "fold0_s": r0["wall_s"], "fold0_speedup": round(f0_sp, 4),
                                      "fold1_s": r1["wall_s"], "fold1_speedup": round(f1_sp, 4)})
            else:
                reason = "admissibility_fail" if not ad0 else "slower_fold0"
                rec["decision"] = f"rolled_back_{reason}"
                rollbacks.append({"gen": gen_idx, "policy": pol, "reason": reason,
                                  "fold0_s": r0["wall_s"], "fold0_speedup": round(f0_sp, 4)})
            f1_str = f"{rec['fold1_s']:5.2f}s({rec['fold1_speedup']:.2f}x)" if rec["fold1_s"] is not None else "       -     "
            print(
                f"[GEN {gen_idx}] {pol:48s} f0={rec['fold0_s']:5.2f}s({rec['fold0_speedup']:.2f}x) "
                f"f1={f1_str} -> {rec['decision']}",
                flush=True,
            )
            records.append(rec)
        gain_pct = 100.0 * (inc_train_speedup - gen_start_speedup) / gen_start_speedup if gen_start_speedup > 0 else 0.0
        generations.append({
            "gen": gen_idx,
            "candidates": records,
            "incumbent_after": incumbent,
            "incumbent_train_s": round(inc_total, 4),
            "incumbent_train_speedup": round(inc_train_speedup, 4),
            "gen_gain_pct": round(gain_pct, 2),
        })
        return records, gain_pct < stop_delta_pct

    # Generation 1
    g1_recs, _ = eval_gen(1, gen1_candidates())
    ranked_g1 = sorted(
        [r for r in g1_recs if r["fold0_ok"]],
        key=lambda r: r["train_speedup"] if r["train_speedup"] is not None else r["fold0_speedup"] * 0.9,
        reverse=True,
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
        f"(paired train speedup {inc_train_speedup:.3f}x)",
        flush=True,
    )

    # Alternating AB/BA gates across all 4 disjoint splits (train folds + held-out + unseen-domain shift)
    fold0_ab = run_ab_ba(disp, BASELINE_POLICY, incumbent, "fold0", COHORTS["fold0"], req_timeout_s,
                         mod_cache=mod_cache, cache_dir=cache_dir, mem_max=mem_max, swap_max=swap_max)
    fold1_ab = run_ab_ba(disp, BASELINE_POLICY, incumbent, "fold1", COHORTS["fold1"], req_timeout_s,
                         mod_cache=mod_cache, cache_dir=cache_dir, mem_max=mem_max, swap_max=swap_max)
    heldout_ab = run_ab_ba(disp, BASELINE_POLICY, incumbent, "heldout", COHORTS["heldout"], req_timeout_s,
                           mod_cache=mod_cache, cache_dir=cache_dir, mem_max=mem_max, swap_max=swap_max)
    shift_ab = run_ab_ba(disp, BASELINE_POLICY, incumbent, "shift", COHORTS["shift"], req_timeout_s,
                         mod_cache=mod_cache, cache_dir=cache_dir, mem_max=mem_max, swap_max=swap_max)

    # Warm incremental single-proof throughput (AB/BA)
    print("[WARM] Measuring verified experiments/hour (AB/BA warm single-proof sessions)", flush=True)
    w_ab_a = eval_warm_capped(disp, BASELINE_POLICY, req_timeout_s, mod_cache=mod_cache, cache_dir=cache_dir,
                              mem_max=mem_max, swap_max=swap_max)
    w_ab_b = eval_warm_capped(disp, incumbent, req_timeout_s, mod_cache=mod_cache, cache_dir=cache_dir,
                              mem_max=mem_max, swap_max=swap_max)
    w_ba_b = eval_warm_capped(disp, incumbent, req_timeout_s, mod_cache=mod_cache, cache_dir=cache_dir,
                              mem_max=mem_max, swap_max=swap_max)
    w_ba_a = eval_warm_capped(disp, BASELINE_POLICY, req_timeout_s, mod_cache=mod_cache, cache_dir=cache_dir,
                              mem_max=mem_max, swap_max=swap_max)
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

    # Strict promotion decision:
    # - must strictly beat baseline on both train folds (fold0 and fold1) and heldout in AB/BA
    # - must have <= 0% regression on unseen-domain shift (zero tolerance for shift regressions)
    train_wins = fold0_ab["wins_both"] and fold1_ab["wins_both"]
    shift_no_regress = (
        shift_ab["admissibility_ok"]
        and shift_ab["base_mean_s"] is not None
        and shift_ab["champ_mean_s"] is not None
        and shift_ab["champ_mean_s"] <= shift_ab["base_mean_s"]
    )
    shift_strictly_faster = shift_ab["wins_both"]
    promote = (
        incumbent != BASELINE_POLICY
        and train_wins
        and heldout_ab["wins_both"]
        and shift_no_regress
        and warm_admiss
    )
    print(
        f"[GATE] promote={promote} champion={incumbent!r} "
        f"(train={train_wins}, heldout={heldout_ab['wins_both']}, "
        f"shift_no_regress={shift_no_regress}, shift_strictly_faster={shift_strictly_faster}, warm={warm_admiss})",
        flush=True,
    )
    # Honest discovery-cost payback accounting across full 4-cohort repo sweep
    if all(x["saved_s"] is not None for x in (fold0_ab, fold1_ab, heldout_ab, shift_ab)):
        saved_per_sweep_s = fold0_ab["saved_s"] + fold1_ab["saved_s"] + heldout_ab["saved_s"] + shift_ab["saved_s"]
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
        "gates": {
            "train_wins_both": train_wins,
            "heldout_wins_both": heldout_ab["wins_both"],
            "shift_no_regress": shift_no_regress,
            "shift_strictly_faster": shift_strictly_faster,
            "warm_admissibility_ok": warm_admiss,
        },
        "stopped_early": stopped_early,
        "rollbacks_count": len(rollbacks),
        "rollbacks": rollbacks,
        "mod_cache": mod_cache,
        "mem_max": mem_max,
        "swap_max": swap_max,
        "cohorts": COHORTS,
        "prewarm_wall_s": prewarm_wall_s,
        "discovery_wall_s": round(discovery_wall_s, 2),
        "discovery_cpu_equiv_s": round(disc_cpu_s, 2),
        "train_baseline": {"fold0_s": base_f0["wall_s"], "fold1_s": base_f1["wall_s"], "total_s": round(base_train_s, 4)},
        "train_champion": {"fold0_s": inc_f0, "fold1_s": inc_f1, "total_s": round(inc_total, 4),
                           "speedup": round(base_train_s / inc_total, 4),
                           "paired_speedup": round(inc_train_speedup, 4)},
        "generations": generations,
        "fold0_ab_ba": fold0_ab,
        "fold1_ab_ba": fold1_ab,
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
    ap.add_argument("--mode", choices=("smoke", "evolve", "eval", "warm", "ab"), default="evolve")
    ap.add_argument("--policy", default=BASELINE_POLICY)
    ap.add_argument("--cohort", choices=tuple(COHORTS.keys()), default="fold0")
    ap.add_argument("--timeout-s", type=int, default=240)
    ap.add_argument("--jobs", "--workers", dest="jobs", type=int, default=2,
                    help="parallel fold0 workers during training (AB/BA is always sequential)")
    ap.add_argument("--mem-max", default=DEFAULT_MEM_MAX,
                    help="per-process systemd MemoryMax cap passed to scripts/capped.sh (default: DISP_MEM_MAX or 2500M)")
    ap.add_argument("--swap-max", default=DEFAULT_SWAP_MAX,
                    help="per-process systemd MemorySwapMax cap passed to scripts/capped.sh (default: DISP_SWAP_MAX or 256M)")
    ap.add_argument("--cold-imports", action="store_true", help="disable persistent on-disk verified-module cache (DISP_MOD_CACHE=0)")
    ap.add_argument("--cache-dir", type=Path, help="override persistent module cache directory (DISP_MOD_CACHE_DIR)")
    ap.add_argument("--out", type=Path)
    args = ap.parse_args()
    if args.jobs < 1:
        ap.error("--jobs/--workers must be >= 1")
    if args.timeout_s < 1:
        ap.error("--timeout-s must be >= 1")
    disp_path = args.disp.resolve()
    cache_dir = args.cache_dir.resolve() if args.cache_dir is not None else None
    mod_cache = not args.cold_imports

    if args.mode == "smoke":
        res = run_smoke(disp_path, args.policy, args.timeout_s, mod_cache=mod_cache, cache_dir=cache_dir,
                        mem_max=args.mem_max, swap_max=args.swap_max)
    elif args.mode == "eval":
        res = eval_cohort_capped(disp_path, args.policy, args.cohort, COHORTS[args.cohort],
                                 req_timeout_s=args.timeout_s, mod_cache=mod_cache, cache_dir=cache_dir,
                                 mem_max=args.mem_max, swap_max=args.swap_max)
    elif args.mode == "ab":
        res = {
            name: run_ab_ba(disp_path, BASELINE_POLICY, args.policy, name, mods, args.timeout_s,
                            mod_cache=mod_cache, cache_dir=cache_dir,
                            mem_max=args.mem_max, swap_max=args.swap_max)
            for name, mods in COHORTS.items()
        }
    elif args.mode == "warm":
        res = eval_warm_capped(disp_path, args.policy, req_timeout_s=args.timeout_s,
                               mod_cache=mod_cache, cache_dir=cache_dir,
                               mem_max=args.mem_max, swap_max=args.swap_max)
    else:
        res = run_evolution(disp_path, args.timeout_s, jobs=args.jobs, mod_cache=mod_cache, cache_dir=cache_dir,
                            mem_max=args.mem_max, swap_max=args.swap_max)

    txt = json.dumps(res, indent=2)
    if args.out:
        args.out.parent.mkdir(parents=True, exist_ok=True)
        args.out.write_text(txt + "\n")
        print(f"WROTE {args.out}", flush=True)
    else:
        print(txt)


if __name__ == "__main__":
    main()
