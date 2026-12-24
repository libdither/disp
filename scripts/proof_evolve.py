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
import hashlib
import json
import os
from pathlib import Path
import queue
import subprocess
import sys
import tempfile
import threading
from time import perf_counter_ns, sleep

ROOT = Path(__file__).resolve().parents[1]
DISP = Path(os.environ.get("DISP_NATIVE") or ROOT / ".disp-cache/native/disp")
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


def sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as f:
        for chunk in iter(lambda: f.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def parse_result_line(line: str, expected_ord: int, expected_path: str) -> tuple[bool, int, int, str]:
    if not line or not line.endswith("\n"):
        return False, 0, 0, f"truncated result line: {line!r}"
    parts = line.rstrip("\n").split(" ", 5)
    if len(parts) != 6 or parts[0] != "RESULT":
        return False, 0, 0, f"malformed result line: {line!r}"
    if parts[1] != str(expected_ord):
        return False, 0, 0, f"ordinal mismatch: expected {expected_ord}, got {parts[1]!r}"
    if parts[5] != expected_path:
        return False, 0, 0, f"path mismatch: expected {expected_path!r}, got {parts[5]!r}"
    ok = parts[2] == "PASS" and int(parts[4]) == 0
    return ok, int(parts[3]), int(parts[4]), "" if ok else line.strip()


class StdinSession:
    """One capped `disp test --verify --stdin --profile --proof-policy=...` session."""

    def __init__(self, disp: Path, policy: str, req_timeout_s: int = 180, session_timeout_s: int = 900,
                 mem_max: str = "5G", swap_max: str = "256M", mod_cache: bool = True,
                 cache_dir: Path | None = None):
        self.disp = disp
        self.policy = policy
        self.req_timeout_s = req_timeout_s
        self.session_timeout_s = session_timeout_s
        self.mem_max = mem_max
        self.swap_max = swap_max
        self.mod_cache = mod_cache
        self.cache_dir = cache_dir
        self.proc: subprocess.Popen[str] | None = None
        self.stdout_q: queue.Queue[str | None] = queue.Queue()
        self.stderr_lines: list[str] = []
        self.threads: list[threading.Thread] = []
        self.ord = 0
        self.failed = False

    def __enter__(self) -> "StdinSession":
        cmd = [
            "env",
            f"DISP_MEM_MAX={self.mem_max}",
            f"DISP_SWAP_MAX={self.swap_max}",
            f"DISP_TIMEOUT={self.session_timeout_s}",
            str(ROOT / "scripts/capped.sh"),
            str(self.disp),
            "test", "--verify", "--stdin", "--profile",
            f"--proof-policy={self.policy}",
        ]
        env = dict(os.environ, DISP_ROOT=str(ROOT), DISP_MOD_CACHE="1" if self.mod_cache else "0")
        if self.cache_dir is not None:
            env["DISP_MOD_CACHE_DIR"] = str(self.cache_dir)
        self.proc = subprocess.Popen(
            cmd, cwd=ROOT, stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.PIPE,
            text=True, env=env,
        )

        def read_out():
            assert self.proc is not None and self.proc.stdout is not None
            for ln in self.proc.stdout:
                self.stdout_q.put(ln)
            self.stdout_q.put(None)

        def read_err():
            assert self.proc is not None and self.proc.stderr is not None
            for ln in self.proc.stderr:
                self.stderr_lines.append(ln)

        for fn in (read_out, read_err):
            t = threading.Thread(target=fn, daemon=True)
            t.start()
            self.threads.append(t)
        return self

    def _kill(self) -> None:
        if self.proc is not None and self.proc.poll() is None:
            self.proc.kill()
            try:
                self.proc.wait(timeout=10)
            except subprocess.TimeoutExpired:
                pass

    def _err_rec(self, rel_path: str, error: str, wall_ns: int) -> dict:
        return {
            "path": rel_path, "ok": False, "error": error,
            "wall_s": round(wall_ns / 1e9, 4), "tests_passed": 0, "tests_failed": 0,
            "decls": 0, "target_decls": 0, "search_ms": 0.0, "check_ms": 0.0,
            "extra_ms": 0.0, "stages": {}, "slowest": None,
        }

    def verify_file(self, rel_path: str) -> dict:
        assert self.proc is not None and self.proc.stdin is not None
        self.ord += 1
        err_before = len(self.stderr_lines)
        t0 = perf_counter_ns()
        try:
            self.proc.stdin.write(f"{rel_path}\n")
            self.proc.stdin.flush()
        except OSError as exc:
            self.failed = True
            return self._err_rec(rel_path, f"pipe write failed: {exc}", perf_counter_ns() - t0)
        try:
            line = self.stdout_q.get(timeout=self.req_timeout_s)
        except queue.Empty:
            self.failed = True
            self._kill()
            return self._err_rec(rel_path, f"timeout>{self.req_timeout_s}s", perf_counter_ns() - t0)
        wall_ns = perf_counter_ns() - t0
        if line is None:
            self.failed = True
            return self._err_rec(rel_path, "session exited early", wall_ns)
        ok, passed, failed_n, err = parse_result_line(line, self.ord, rel_path)
        if not ok:
            self.failed = True
            return self._err_rec(rel_path, err, wall_ns)
        # Allow stderr reader thread to drain lines flushed before RESULT was written.
        deadline = perf_counter_ns() + 250_000_000
        prev_len = -1
        while perf_counter_ns() < deadline:
            cur_len = len(self.stderr_lines)
            if cur_len > err_before and any(ln.startswith("verify_edges_ns ") and rel_path in ln for ln in self.stderr_lines[err_before:]):
                break
            if cur_len == prev_len and cur_len > err_before:
                break
            prev_len = cur_len
            sleep(0.005)
        search_ms = 0.0
        check_ms = 0.0
        extra_ms = 0.0
        decls = 0
        target_decls = 0
        stages: Counter[str] = Counter()
        slowest = None
        for ln in list(self.stderr_lines[err_before:]):
            if ln.startswith("verify_ns "):
                parts = ln[10:].strip().rsplit(" ", 8)
                if len(parts) == 9:
                    vp, decl, a, b, c, d, nd, ex, st = parts
                    s = (int(b) - int(a)) / 1e6
                    ch = (int(c) - int(b)) / 1e6
                    ex_ms = (int(d) - int(c)) / 1e6
                    tot = (int(d) - int(a)) / 1e6
                    search_ms += s
                    check_ms += ch
                    extra_ms += ex_ms
                    decls += 1
                    if vp == rel_path or vp.endswith("/" + rel_path):
                        target_decls += 1
                    stages[st] += 1
                    if slowest is None or tot > slowest["total_ms"]:
                        slowest = {
                            "decl": f"{Path(vp).name}:{decl}",
                            "total_ms": round(tot, 2),
                            "search_ms": round(s, 2),
                            "check_ms": round(ch, 2),
                            "extra_ms": round(ex_ms, 2),
                            "deps": int(nd),
                            "stage": st,
                        }
        return {
            "path": rel_path,
            "ok": True,
            "tests_passed": passed,
            "tests_failed": failed_n,
            "wall_s": round(wall_ns / 1e9, 4),
            "decls": decls,
            "target_decls": target_decls,
            "search_ms": round(search_ms, 2),
            "check_ms": round(check_ms, 2),
            "extra_ms": round(extra_ms, 2),
            "stages": dict(stages),
            "slowest": slowest,
        }

    def __exit__(self, exc_type, exc, tb) -> None:
        if self.proc is None:
            return
        if exc_type is None and not self.failed:
            if self.proc.poll() is None:
                try:
                    assert self.proc.stdin is not None
                    self.proc.stdin.write("\n")
                    self.proc.stdin.flush()
                    self.proc.stdin.close()
                except OSError:
                    pass
            try:
                rc = self.proc.wait(timeout=30)
            except subprocess.TimeoutExpired:
                self._kill()
                raise RuntimeError("verification session hung on shutdown")
            for t in self.threads:
                t.join(timeout=5)
            trailing = []
            while True:
                try:
                    item = self.stdout_q.get_nowait()
                except queue.Empty:
                    break
                if item is not None:
                    trailing.append(item)
            if trailing:
                raise RuntimeError(f"unexpected trailing stdout on shutdown: {trailing!r}")
            if rc != 0:
                raise RuntimeError(f"verification session exited with rc={rc}: {''.join(self.stderr_lines[-20:])}")
        else:
            self._kill()


def eval_cohort(disp: Path, policy: str, cohort_name: str, modules: list[str],
                req_timeout_s: int = 180, session_timeout_s: int = 900,
                preload: list[str] | None = None, mod_cache: bool = True,
                cache_dir: Path | None = None) -> dict:
    t0 = perf_counter_ns()
    per_mod = []
    preload_res = []
    all_ok = True
    error = None
    try:
        with StdinSession(disp, policy, req_timeout_s=req_timeout_s, session_timeout_s=session_timeout_s,
                          mod_cache=mod_cache, cache_dir=cache_dir) as sess:
            for p in (preload or []):
                r = sess.verify_file(p)
                preload_res.append(r)
                if not r["ok"]:
                    all_ok = False
                    error = f"preload {p}: {r.get('error')}"
                    break
            if all_ok:
                for m in modules:
                    r = sess.verify_file(m)
                    per_mod.append(r)
                    if not r["ok"]:
                        all_ok = False
                        error = f"{m}: {r.get('error')}"
                        break
    except Exception as exc:
        all_ok = False
        error = str(exc)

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
        "decls": sum(r.get("decls", 0) for r in per_mod),
        "target_decls": sum(r.get("target_decls", 0) for r in per_mod),
        "search_ms": round(sum(r.get("search_ms", 0.0) for r in per_mod), 2),
        "check_ms": round(sum(r.get("check_ms", 0.0) for r in per_mod), 2),
        "extra_ms": round(sum(r.get("extra_ms", 0.0) for r in per_mod), 2),
        "stages": dict(stages),
        "modules": per_mod,
    }


def eval_warm_single_change(disp: Path, policy: str, req_timeout_s: int = 240,
                            mod_cache: bool = True, cache_dir: Path | None = None) -> dict:
    """Measure warm single-proof incremental verification (verified experiments/hour)."""
    with tempfile.TemporaryDirectory(prefix="proof-warm-") as td:
        td_path = Path(td)
        # Preload via ONE wrapper file using exact absolute import paths so all shared
        # dependencies are cached in `mod_cache` before timing single-proof edits!
        warmup = td_path / "00_warmup.disp"
        warmup.write_text(f'''open use "{ROOT}/lib/surface.disp"
open use "{ROOT}/lib/wire/word_laws.disp"
open use "{ROOT}/lib/wire/bit_laws.disp"
open use "{ROOT}/lib/wire/bit_expr.disp"
open use "{ROOT}/lib/wire/graph.disp"
open use "{ROOT}/lib/wire/bit_cong.disp"
open use "{ROOT}/lib/wire/bit_specs.disp"
test 1 = 1
''')
        preload = [str(warmup)]
        snippets = [
            (
                "exp_add_comm",
                f'''open use "{ROOT}/lib/surface.disp"
open use "{ROOT}/lib/wire/word_laws.disp"
open use "{ROOT}/lib/wire/bit_laws.disp"
open use "{ROOT}/lib/wire/bit_expr.disp"
open use "{ROOT}/lib/wire/graph.disp"
open use "{ROOT}/lib/wire/bit_cong.disp"
open use "{ROOT}/lib/wire/bit_specs.disp"
let bx : BitExpr := BitExpr.BVar(0)
let e1 : BitExpr := BitExpr.BXor(bx, clear_lsb_expr)
let e2 : BitExpr := BitExpr.BXor(clear_lsb_expr, bx)
exp_sq : {{d : Nat}} -> SimSquare(Nat -> Word(d), Word(d), BitExpr, Nat -> Word(d), Word(d),
    {{rho}} => bit_eval(d, rho, e1), {{rho}} => rho,
    {{code, rho}} => bit_eval(d, rho, code), {{_rho, v}} => v, e2) :=
    {{d}} => bit_sim_square(d, e1, e2, {{rho}} => bit_xor_swap(d, rho, bx, bx, clear_lsb_expr, clear_lsb_expr,
        bit_refl_sound(d, rho, bx), bit_refl_sound(d, rho, clear_lsb_expr)))
test 1 = 1
''',
            ),
            (
                "exp_and_comm",
                f'''open use "{ROOT}/lib/surface.disp"
open use "{ROOT}/lib/wire/word_laws.disp"
open use "{ROOT}/lib/wire/bit_laws.disp"
open use "{ROOT}/lib/wire/bit_expr.disp"
open use "{ROOT}/lib/wire/graph.disp"
open use "{ROOT}/lib/wire/bit_cong.disp"
open use "{ROOT}/lib/wire/bit_specs.disp"
let bx : BitExpr := BitExpr.BVar(0)
let e1 : BitExpr := BitExpr.BAnd(bx, isolate_lsb_expr)
let e2 : BitExpr := BitExpr.BAnd(isolate_lsb_expr, bx)
exp_sq : {{d : Nat}} -> SimSquare(Nat -> Word(d), Word(d), BitExpr, Nat -> Word(d), Word(d),
    {{rho}} => bit_eval(d, rho, e1), {{rho}} => rho,
    {{code, rho}} => bit_eval(d, rho, code), {{_rho, v}} => v, e2) :=
    {{d}} => bit_sim_square(d, e1, e2, {{rho}} => bit_and_swap(d, rho, bx, bx, isolate_lsb_expr, isolate_lsb_expr,
        bit_refl_sound(d, rho, bx), bit_refl_sound(d, rho, isolate_lsb_expr)))
test 1 = 1
''',
            ),
            (
                "exp_nested_xor_and",
                f'''open use "{ROOT}/lib/surface.disp"
open use "{ROOT}/lib/wire/word_laws.disp"
open use "{ROOT}/lib/wire/bit_laws.disp"
open use "{ROOT}/lib/wire/bit_expr.disp"
open use "{ROOT}/lib/wire/graph.disp"
open use "{ROOT}/lib/wire/bit_cong.disp"
open use "{ROOT}/lib/wire/bit_specs.disp"
let bx : BitExpr := BitExpr.BVar(0)
let x1 : BitExpr := BitExpr.BXor(bx, clear_lsb_expr)
let x2 : BitExpr := BitExpr.BXor(clear_lsb_expr, bx)
let a1 : BitExpr := BitExpr.BAnd(bx, isolate_lsb_expr)
let a2 : BitExpr := BitExpr.BAnd(isolate_lsb_expr, bx)
let e1 : BitExpr := BitExpr.BAdd(x1, a1)
let e2 : BitExpr := BitExpr.BAdd(x2, a2)
exp_sq : {{d : Nat}} -> SimSquare(Nat -> Word(d), Word(d), BitExpr, Nat -> Word(d), Word(d),
    {{rho}} => bit_eval(d, rho, e1), {{rho}} => rho,
    {{code, rho}} => bit_eval(d, rho, code), {{_rho, v}} => v, e2) :=
    {{d}} => bit_sim_square(d, e1, e2, {{rho}} => bit_add_cong(d, rho,
        x1, x2, a1, a2,
        bit_xor_swap(d, rho, bx, bx, clear_lsb_expr, clear_lsb_expr, bit_refl_sound(d, rho, bx), bit_refl_sound(d, rho, clear_lsb_expr)),
        bit_and_swap(d, rho, bx, bx, isolate_lsb_expr, isolate_lsb_expr, bit_refl_sound(d, rho, bx), bit_refl_sound(d, rho, isolate_lsb_expr))))
test 1 = 1
''',
            ),
            (
                "exp_word_plus_comm3",
                f'''open use "{ROOT}/lib/surface.disp"
open use "{ROOT}/lib/wire/word_laws.disp"
plus3_swap : {{d : Nat, a : Word(d), b : Word(d), c : Word(d)}} ->
    Eq(plus(d, plus(d, a, b), c), plus(d, c, plus(d, b, a))) :=>
    seq(plus_comm(d, plus(d, a, b), c), seq(plus_comm(d, a, b), qed))
test 1 = 1
''',
            ),
            (
                "exp_word_zero_lr",
                f'''open use "{ROOT}/lib/surface.disp"
open use "{ROOT}/lib/wire/word_laws.disp"
plus_zero_both : {{d : Nat, a : Word(d)}} ->
    Eq(plus(d, zeros(d), plus(d, a, zeros(d))), a) :=>
    seq(plus_zero_r(d, a), seq(plus_zero_l(d, a), qed))
test 1 = 1
''',
            ),
            (
                "exp_bit_sub_cancel_comm",
                f'''open use "{ROOT}/lib/surface.disp"
open use "{ROOT}/lib/wire/word_laws.disp"
open use "{ROOT}/lib/wire/bit_laws.disp"
sub_cancel_comm : {{d : Nat, a : Word(d), b : Word(d)}} ->
    Eq(bsub(d, plus(d, b, a), b), a) :=>
    seq(plus_comm(d, b, a), seq(bsub_add_cancel(d, a, b), qed))
test 1 = 1
''',
            ),
        ]
        paths = []
        for nm, src in snippets:
            p = td_path / f"{nm}.disp"
            p.write_text(src)
            paths.append(str(p))
        res = eval_cohort(disp, policy, "warm_single_proof", paths,
                          req_timeout_s=req_timeout_s, session_timeout_s=600, preload=preload,
                          mod_cache=mod_cache, cache_dir=cache_dir)
        n = len(paths)
        mean_s = res["wall_s"] / n if n and res["ok"] else 0.0
        res["mean_single_proof_s"] = round(mean_s, 4)
        res["verified_experiments_per_hour"] = round(3600.0 / mean_s, 1) if mean_s > 0 else 0.0
        # Also measure fresh-process single-proof throughput backed by the persistent disk cache.
        if mod_cache and res["ok"]:
            fresh_runs = []
            env = dict(os.environ, DISP_ROOT=str(ROOT), DISP_MOD_CACHE="1",
                       DISP_MEM_MAX="5G", DISP_SWAP_MAX="256M", DISP_TIMEOUT=str(req_timeout_s))
            if cache_dir is not None:
                env["DISP_MOD_CACHE_DIR"] = str(cache_dir)
            for p in paths:
                t0 = perf_counter_ns()
                try:
                    r = subprocess.run(
                        [str(ROOT / "scripts/capped.sh"), str(disp), "test", "--verify", "--profile",
                         f"--proof-policy={policy}", p],
                        cwd=ROOT, env=env, text=True, capture_output=True,
                        timeout=req_timeout_s + 30,
                    )
                    w_s = (perf_counter_ns() - t0) / 1e9
                    fresh_runs.append({"path": p, "ok": r.returncode == 0, "rc": r.returncode, "wall_s": round(w_s, 4)})
                except subprocess.TimeoutExpired:
                    w_s = (perf_counter_ns() - t0) / 1e9
                    fresh_runs.append({"path": p, "ok": False, "rc": 124, "error": f"timeout>{req_timeout_s + 30}s", "wall_s": round(w_s, 4)})
            fresh_ok = all(fr["ok"] for fr in fresh_runs)
            res["fresh_disk_cache_ok"] = fresh_ok
            res["fresh_disk_cache_runs"] = fresh_runs
            if fresh_ok:
                f_mean = sum(fr["wall_s"] for fr in fresh_runs) / len(fresh_runs)
                res["fresh_disk_cache_mean_s"] = round(f_mean, 4)
                res["fresh_disk_cache_exp_per_hour"] = round(3600.0 / f_mean, 1) if f_mean > 0 else 0.0
        return res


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


def prewarm_cohort_imports(disp: Path, req_timeout_s: int, cache_dir: Path | None = None) -> float:
    """Populate the persistent on-disk cache for every cohort's transitive imports before timing."""
    t0 = perf_counter_ns()
    all_mods = [m for name in ("fold0", "fold1", "heldout", "shift") for m in COHORTS[name]]
    prewarm_policy = "closure:0:2048,mod:0:2048,full|auto|stage_first"
    print(f"[PREWARM] Warming persistent import cache across {len(all_mods)} cohort modules ({prewarm_policy})", flush=True)
    r = eval_cohort(disp, prewarm_policy, "prewarm", all_mods,
                    req_timeout_s=max(req_timeout_s, 300), session_timeout_s=1200,
                    mod_cache=True, cache_dir=cache_dir)
    if not r["ok"]:
        raise RuntimeError(f"Prewarm failed: {r['error']}")
    wall_s = (perf_counter_ns() - t0) / 1e9
    print(f"[PREWARM] Done in {wall_s:.2f}s (decls={r['decls']}, target_decls={r['target_decls']})", flush=True)
    return round(wall_s, 2)


def run_evolution(disp: Path, req_timeout_s: int, stop_delta_pct: float = 1.0, jobs: int = 2,
                  mod_cache: bool = True, cache_dir: Path | None = None) -> dict:
    prewarm_wall_s = prewarm_cohort_imports(disp, req_timeout_s, cache_dir=cache_dir) if mod_cache else 0.0
    disc_t0 = perf_counter_ns()
    disc_cpu_s = 0.0
    kernel_sha = sha256_file(ROOT / "core/kernel.disp")
    lock_sha = sha256_file(ROOT / "core/kernel.lock.json")

    print(f"[GEN 0] Baseline {BASELINE_POLICY} on fold0 and fold1 (jobs={jobs}, mod_cache={mod_cache})", flush=True)
    base_f0 = eval_cohort(disp, BASELINE_POLICY, "fold0", COHORTS["fold0"], req_timeout_s=req_timeout_s, mod_cache=mod_cache, cache_dir=cache_dir)
    base_f1 = eval_cohort(disp, BASELINE_POLICY, "fold1", COHORTS["fold1"], req_timeout_s=req_timeout_s, mod_cache=mod_cache, cache_dir=cache_dir)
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
        nonlocal incumbent, inc_f0, inc_f1, inc_total, disc_cpu_s
        records = []
        gen_start_inc = inc_total
        # Evaluate fold0 across candidates (optionally in parallel with max 2 workers).
        if jobs > 1 and len(candidates) > 1:
            with ThreadPoolExecutor(max_workers=jobs) as pool:
                f0_results = list(pool.map(
                    lambda pol: eval_cohort(disp, pol, "fold0", COHORTS["fold0"], req_timeout_s=req_timeout_s, mod_cache=mod_cache, cache_dir=cache_dir),
                    candidates,
                ))
        else:
            f0_results = [eval_cohort(disp, pol, "fold0", COHORTS["fold0"], req_timeout_s=req_timeout_s, mod_cache=mod_cache, cache_dir=cache_dir) for pol in candidates]

        # Rank admissible fold0 improvers and check top candidates on fold1 sequentially for clean timing.
        scored = []
        for pol, r0 in zip(candidates, f0_results):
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
                r1 = eval_cohort(disp, pol, "fold1", COHORTS["fold1"], req_timeout_s=req_timeout_s, mod_cache=mod_cache, cache_dir=cache_dir)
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
