#!/usr/bin/env python
"""Bracketed AB/BA benchmark for Layer 2 checkers (`lib/checkers/trie_checker_e2e.disp` or custom proposals).

Compares Layer 1 `core/kernel.disp` (`K.check_cert` or flat-store `FlatK.check_cert`)
against a Layer 2 candidate checker under strictly alternating AB/BA process pairs:
  - Each invocation runs in a fresh memory-capped process (via `scripts/capped.sh` or `RLIMIT_AS`
    fallback when `DISP_NO_CAP=1` inside an already-capped slice/namespace) with process-group
    cleanup on timeout and a clean `APPLY_MEMO` table / heap.
  - Pure in-process checker evaluation time is measured in exact integer nanoseconds via
    `IO.monotonic_ns` with anti-hoisting guards (`check_all` / dynamic branch on `start.is_nil`).
  - Every generated driver executes negative/tampered-certificate checks (`== false`) before timing
    so trivially accepting checkers fail closed.
  - Separate `--baseline-root` and `--candidate-root` directories isolate the pinned baseline from
    the candidate worktree when invoked by `scripts/rsi/checker_gate.py`.

Workloads:
  - `small_real`:      6 real production certs (`nat_add`, `add_rhs`, `ack`, `reuse_left`, `tr_add`, `tr_ack`)
                       translated via `Prod.D_prod` onto flat-store `core/kernel.disp`.
  - `small_real_prod`: Same 6 real production certs checked directly by `K.check_cert` vs `Trie.F_trie_prod`.
  - `scale_<N>`:       `N` flat dependency certs exporting `LTyped` facts (`1..N : K.Any`) queried
                       oldest-first via `N` `PureOp.Cut` + `PureOp.Check(0)` lookups.
  - `unseen_shift`:    128 flat dependency certs with compound pair keys `(k, (k, t))` (disjoint key shape
                       from sequential unary Nats for Phase E strict <= 0% shift gating).

Presets:
  - `layer2_trie_small`: heldout = `small_real`, shift = `unseen_shift`
  - `layer2_trie_scale`: heldout = `scale_256`, shift = `unseen_shift`
  - `layer2_trie_all`:   full exploratory suite (`small_real`, `small_real_prod`, `scale_4..256`,
                         depth/hash A/B, and `unseen_shift`).
"""

from __future__ import annotations

import argparse
import ctypes
import json
import os
from pathlib import Path
import posixpath
import re
import resource
import signal
import statistics
import subprocess
import sys
import tempfile
import threading
import time
from typing import Any

ROOT = Path(__file__).resolve().parents[1]
DISP_IDENT_RE = re.compile(r"^[A-Za-z_][A-Za-z0-9_]*$")
MEM_SIZE_RE = re.compile(r"^\s*(\d+)\s*([KMGkmg]?)[Bb]?\s*$")
PR_SET_PDEATHSIG = 1
_TERM_SIGNALS = (signal.SIGTERM, signal.SIGINT)
_ACTIVE_CHILD_PGID: int | None = None


def _set_pdeathsig() -> None:
    """Restore unblocked term signals in child and ask Linux kernel to SIGKILL child if parent dies."""
    if hasattr(signal, "pthread_sigmask"):
        signal.pthread_sigmask(signal.SIG_UNBLOCK, _TERM_SIGNALS)
    if sys.platform.startswith("linux"):
        try:
            ctypes.CDLL("libc.so.6").prctl(PR_SET_PDEATHSIG, signal.SIGKILL)
        except OSError:
            pass


def _install_signal_handlers() -> None:
    def _on_term(signum: int, _frame: Any) -> None:
        pgid = _ACTIVE_CHILD_PGID
        if pgid is not None:
            try:
                os.killpg(pgid, signal.SIGKILL)
            except OSError:
                pass
        raise SystemExit(128 + signum)

    signal.signal(signal.SIGTERM, _on_term)
    signal.signal(signal.SIGINT, _on_term)


def _parse_mem_bytes(raw: str, default_bytes: int = 5 * 1024**3) -> int:
    m = MEM_SIZE_RE.match(raw)
    if not m:
        return default_bytes
    val = int(m.group(1))
    unit = m.group(2).upper()
    mult = {"": 1, "K": 1024, "M": 1024**2, "G": 1024**3}[unit]
    return max(256 * 1024**2, val * mult)


def _validate_candidate_module(raw: str) -> str:
    if not raw or any(ord(ch) < 32 or ord(ch) == 127 or ch.isspace() for ch in raw):
        raise ValueError(f"invalid candidate module path: {raw!r}")
    if raw.startswith(("/", "\\")) or '"' in raw or "'" in raw or "\\" in raw:
        raise ValueError(f"candidate module must be a clean repo-relative path: {raw!r}")
    norm = posixpath.normpath(raw)
    while norm.startswith("./"):
        norm = norm[2:]
    if not (norm.startswith("lib/") and norm.endswith(".disp")) or norm == ".." or norm.startswith("../"):
        raise ValueError(f"candidate module must reside under lib/**/*.disp: {norm!r}")
    return norm


def _make_harness_source(
    workload: str,
    checker_expr: str,
    *,
    baseline_root: Path,
    cand_module: str | None = None,
) -> str:
    """Generate a self-contained Disp `run` driver with pinned baseline fixtures, negative checks, and `IO.monotonic_ns` timing."""
    uses_trie = "Trie." in checker_expr
    uses_cand = ("Cand." in checker_expr) and (cand_module is not None)
    uses_bench = workload in ("small_real", "small_real_prod")
    uses_prod = workload == "small_real"

    imports = [
        "// Generated benchmark driver for Layer 2 checker evaluation.",
        'open use "lib/surface.disp"',
        'open use raw "lib/raw_util.disp"',
        'open use raw "lib/io.disp"',
        'let Flat := use raw "core/store_flat.disp"',
        'let Eff := use raw "core/eff.disp"',
        'let FlatK := use raw "core/kernel.disp" { Store := Flat.FlatStore }',
        'let K := use raw "core/kernel.disp"',
    ]
    # Load benchmark workload fixtures from `baseline_root` by absolute path so candidate diffs can never alter them.
    if uses_bench:
        bench_abs = (baseline_root / "lib/checkers/rule_elim_bench.disp").resolve().as_posix()
        imports.append(f'let Bench := use "{bench_abs}"')
    if uses_prod:
        prod_abs = (baseline_root / "lib/checkers/prod_translator.disp").resolve().as_posix()
        imports.append(f'let Prod := use "{prod_abs}"')
    if uses_trie:
        imports.append('let Trie := use "lib/checkers/trie_checker_e2e.disp"')
    if uses_cand:
        imports.append(f'let Cand := use "{cand_module}"')
    imports.append("let eff_bind := IO.bind")
    imports.append("")
    imports.append("let rec check_all := {f, xs} =>")
    imports.append("\tif (xs.is_nil) { true }")
    imports.append("\telse { f(xs.head) && check_all(f, xs.tail) }")
    imports.append("")
    # Negative sanity checks run outside the timer so trivially accepting checkers fail closed.
    imports.append("let neg_bad_val := (K.ROW_BASE, [], K.Unit, 1, Eff.eff_op((0, 16), t))")
    imports.append("let neg_bad_row := ([(99, t)], [], K.Unit, t, Eff.eff_op((0, 16), t))")
    imports.append("let neg_checks_pass := {f} => not(f(t)) && not(f(neg_bad_val)) && not(f(neg_bad_row))")
    header = "\n".join(imports) + "\n"

    if workload == "small_real":
        body = f"""
let certs := [
\tProd.D_prod(Bench.cert_nat_add),
\tProd.D_prod(Bench.cert_add_rhs),
\tProd.D_prod(Bench.cert_ack),
\tProd.D_prod(Bench.cert_reuse_left),
\tProd.D_prod(Bench.cert_tr_add),
\tProd.D_prod(Bench.cert_tr_ack)
]

let chk := {checker_expr}
main := {{
\tif (not(neg_checks_pass(chk))) {{
\t\t_ <- IO.eprint("FAIL_NEGATIVE")
\t\tIO.exit(1)
\t}} else {{
\t\tstart <- IO.monotonic_ns
\t\tlet xs := if (start.is_nil) {{ [] }} else {{ certs }}
\t\tlet ok := check_all(chk, xs)
\t\tif (ok) {{
\t\t\tstop <- IO.monotonic_ns
\t\t\tIO.print(raw_str_concat(["BENCH ", start, " ", stop]))
\t\t}} else {{
\t\t\t_ <- IO.eprint("FAIL")
\t\t\tIO.exit(1)
\t\t}}
\t}}
}}
"""
    elif workload == "small_real_prod":
        body = f"""
let certs := [
\tBench.cert_nat_add,
\tBench.cert_add_rhs,
\tBench.cert_ack,
\tBench.cert_reuse_left,
\tBench.cert_tr_add,
\tBench.cert_tr_ack
]

let chk := {checker_expr}
main := {{
\tif (not(neg_checks_pass(chk))) {{
\t\t_ <- IO.eprint("FAIL_NEGATIVE")
\t\tIO.exit(1)
\t}} else {{
\t\tstart <- IO.monotonic_ns
\t\tlet xs := if (start.is_nil) {{ [] }} else {{ certs }}
\t\tlet ok := check_all(chk, xs)
\t\tif (ok) {{
\t\t\tstop <- IO.monotonic_ns
\t\t\tIO.print(raw_str_concat(["BENCH ", start, " ", stop]))
\t\t}} else {{
\t\t\t_ <- IO.eprint("FAIL")
\t\t\tIO.exit(1)
\t\t}}
\t}}
}}
"""
    elif workload.startswith("scale_"):
        parts = workload.split("_")
        n_deps = int(parts[1])
        q_queries = int(parts[2]) if len(parts) > 2 else n_deps
        body = f"""
let rec mk_nat_deps := {{n, cur}} =>
\tif (is_zero(n)) {{ [] }}
\telse {{
\t\tlet c := (K.ROW_BASE, [], K.Any, cur, Eff.eff_op((0, 16), t))
\t\tcons(c, mk_nat_deps(nat_pred(n), succ(cur)))
\t}}

let p_check0 := Eff.eff_op((0, 0), t)
let p_done := Eff.eff_op((0, 16), t)

let rec mk_nat_cut_pf := {{q, cur}} =>
\tif (is_zero(q)) {{ p_done }}
\telse {{ Eff.eff_op((4, (K.Any, cur)), (p_check0, mk_nat_cut_pf(nat_pred(q), succ(cur)))) }}

let query_cert := (
\tK.ROW_BASE,
\tmk_nat_deps({n_deps}, 1),
\tK.Unit,
\tt,
\tmk_nat_cut_pf({q_queries}, 1)
)

let chk := {checker_expr}
main := {{
\tif (not(neg_checks_pass(chk))) {{
\t\t_ <- IO.eprint("FAIL_NEGATIVE")
\t\tIO.exit(1)
\t}} else {{
\t\tstart <- IO.monotonic_ns
\t\tlet g := if (start.is_nil) {{ t }} else {{ query_cert }}
\t\tlet ok := chk(g)
\t\tif (ok) {{
\t\t\tstop <- IO.monotonic_ns
\t\t\tIO.print(raw_str_concat(["BENCH ", start, " ", stop]))
\t\t}} else {{
\t\t\t_ <- IO.eprint("FAIL")
\t\t\tIO.exit(1)
\t\t}}
\t}}
}}
"""
    elif workload == "unseen_shift":
        body = f"""
let rec mk_compound_deps := {{n, cur}} =>
\tif (is_zero(n)) {{ [] }}
\telse {{
\t\tlet c := (K.ROW_BASE, [], K.Any, (cur, (cur, t)), Eff.eff_op((0, 16), t))
\t\tcons(c, mk_compound_deps(nat_pred(n), succ(cur)))
\t}}

let p_check0 := Eff.eff_op((0, 0), t)
let p_done := Eff.eff_op((0, 16), t)

let rec mk_compound_cut_pf := {{q, cur}} =>
\tif (is_zero(q)) {{ p_done }}
\telse {{ Eff.eff_op((4, (K.Any, (cur, (cur, t)))), (p_check0, mk_compound_cut_pf(nat_pred(q), succ(cur)))) }}

let shift_cert := (
\tK.ROW_BASE,
\tmk_compound_deps(128, 1),
\tK.Unit,
\tt,
\tmk_compound_cut_pf(128, 1)
)

let chk := {checker_expr}
main := {{
\tif (not(neg_checks_pass(chk))) {{
\t\t_ <- IO.eprint("FAIL_NEGATIVE")
\t\tIO.exit(1)
\t}} else {{
\t\tstart <- IO.monotonic_ns
\t\tlet g := if (start.is_nil) {{ t }} else {{ shift_cert }}
\t\tlet ok := chk(g)
\t\tif (ok) {{
\t\t\tstop <- IO.monotonic_ns
\t\t\tIO.print(raw_str_concat(["BENCH ", start, " ", stop]))
\t\t}} else {{
\t\t\t_ <- IO.eprint("FAIL")
\t\t\tIO.exit(1)
\t\t}}
\t}}
}}
"""
    else:
        raise ValueError(f"unknown workload: {workload}")
    return header + body


def _parse_bench_eval_ns(stdout_text: str) -> int:
    for ln in reversed(stdout_text.splitlines()):
        parts = ln.strip().split()
        if len(parts) == 3 and parts[0] == "BENCH":
            t0 = int(parts[1])
            t1 = int(parts[2])
            if t1 > t0:
                return t1 - t0
            raise RuntimeError(f"non-positive BENCH interval: {ln!r}")
    raise RuntimeError(f"missing BENCH timestamp line in stdout: {stdout_text[-500:]!r}")


_SYSTEMD_USER_OK: bool | None = None


def _systemd_user_available() -> bool:
    global _SYSTEMD_USER_OK
    if _SYSTEMD_USER_OK is None:
        try:
            r = subprocess.run(["systemd-run", "--user", "--scope", "-q", "true"], capture_output=True, timeout=5)
            _SYSTEMD_USER_OK = r.returncode == 0
        except (OSError, subprocess.SubprocessError):
            _SYSTEMD_USER_OK = False
    return _SYSTEMD_USER_OK


def _build_child_cmd(compiler: Path, harness_path: Path, env: dict[str, str], timeout_s: int) -> tuple[list[str], Any]:
    capped_sh = (ROOT / "scripts/capped.sh").resolve()
    raw_cmd = [str(compiler), "run", str(harness_path)]
    if env.get("DISP_NO_CAP") != "1" and capped_sh.is_file() and _systemd_user_available():
        return ([str(capped_sh), *raw_cmd], _set_pdeathsig)

    mem_bytes = _parse_mem_bytes(env.get("DISP_MEM_MAX", "5G"))

    def _apply_limits() -> None:
        _set_pdeathsig()
        try:
            soft, hard = resource.getrlimit(resource.RLIMIT_AS)
            new_soft = mem_bytes if hard == resource.RLIM_INFINITY else min(mem_bytes, hard)
            resource.setrlimit(resource.RLIMIT_AS, (new_soft, hard))
        except (OSError, ValueError):
            pass

    return (raw_cmd, _apply_limits)


def run_single(
    compiler: Path,
    harness_path: Path,
    work_root: Path,
    scratch: Path,
    env: dict[str, str],
    timeout_s: int = 120,
) -> dict[str, Any]:
    out_path = scratch / f"{harness_path.stem}.stdout"
    err_path = scratch / f"{harness_path.stem}.stderr"
    run_env = dict(env)
    run_env["DISP_ROOT"] = str(work_root)
    run_env.setdefault("DISP_TIMEOUT", str(timeout_s))
    cmd, preexec = _build_child_cmd(compiler, harness_path, run_env, timeout_s)

    t0 = time.monotonic()
    with out_path.open("w+", encoding="utf-8") as fout, err_path.open("w+", encoding="utf-8") as ferr:
        global _ACTIVE_CHILD_PGID
        use_sigmask = hasattr(signal, "pthread_sigmask")
        if use_sigmask:
            signal.pthread_sigmask(signal.SIG_BLOCK, _TERM_SIGNALS)
        try:
            proc = subprocess.Popen(
                cmd,
                cwd=work_root,
                env=run_env,
                stdout=fout,
                stderr=ferr,
                text=True,
                start_new_session=True,
                preexec_fn=preexec,
            )
            _ACTIVE_CHILD_PGID = proc.pid
        finally:
            if use_sigmask:
                signal.pthread_sigmask(signal.SIG_UNBLOCK, _TERM_SIGNALS)
        lock = threading.Lock()
        done = False
        timed_out = False

        def _kill_group() -> None:
            try:
                os.killpg(proc.pid, signal.SIGKILL)
            except OSError:
                try:
                    proc.kill()
                except OSError:
                    pass

        def _on_timeout() -> None:
            nonlocal timed_out
            with lock:
                if done:
                    return
                timed_out = True
                _kill_group()

        timer = threading.Timer(timeout_s, _on_timeout)
        timer.start()
        try:
            _, status, usage = os.wait4(proc.pid, 0)
            rc = os.waitstatus_to_exitcode(status)
            with lock:
                done = True
                proc.returncode = rc
        except BaseException:
            with lock:
                if not done:
                    _kill_group()
                    done = True
            try:
                proc.wait(timeout=5)
            except Exception:
                pass
            raise
        finally:
            timer.cancel()
            timer.join(timeout=1.0)
            if use_sigmask:
                signal.pthread_sigmask(signal.SIG_BLOCK, _TERM_SIGNALS)
            try:
                if _ACTIVE_CHILD_PGID == proc.pid:
                    _ACTIVE_CHILD_PGID = None
            finally:
                if use_sigmask:
                    signal.pthread_sigmask(signal.SIG_UNBLOCK, _TERM_SIGNALS)

        wall_ms = (time.monotonic() - t0) * 1000.0
        cpu_ms = (usage.ru_utime + usage.ru_stime) * 1000.0
        fout.seek(0)
        ferr.seek(0)
        out = fout.read()
        err = ferr.read()
    if timed_out:
        raise RuntimeError(f"benchmark harness timed out after {timeout_s}s: {harness_path.name}")
    if rc != 0:
        raise RuntimeError(f"benchmark harness failed (rc={rc}): {out[-500:]} {err[-500:]}")
    eval_ns = _parse_bench_eval_ns(out)
    return {
        "eval_ns": eval_ns,
        "eval_ms": eval_ns / 1e6,
        "wall_ms": wall_ms,
        "cpu_ms": cpu_ms,
        "rss_mib": round(usage.ru_maxrss / 1024.0, 1),
    }


def run_ab_ba_suite(
    compiler: Path,
    *,
    workload: str,
    baseline_expr: str,
    candidate_expr: str,
    pairs: int,
    baseline_root: Path,
    candidate_root: Path,
    scratch: Path,
    base_env: dict[str, str],
    cand_env: dict[str, str],
    cand_module: str | None = None,
) -> dict[str, Any]:
    base_file = scratch / f"{workload}_base.disp"
    cand_file = scratch / f"{workload}_cand.disp"
    base_file.write_text(_make_harness_source(workload, baseline_expr, baseline_root=baseline_root), encoding="utf-8")
    cand_file.write_text(
        _make_harness_source(workload, candidate_expr, baseline_root=baseline_root, cand_module=cand_module),
        encoding="utf-8",
    )

    # Warm module cache once per arm in its own isolated root so timed pairs measure runtime checking.
    run_single(compiler, base_file, baseline_root, scratch, base_env)
    run_single(compiler, cand_file, candidate_root, scratch, cand_env)

    results: list[dict[str, Any]] = []
    for i in range(pairs):
        order = "AB" if (i % 2 == 0) else "BA"
        if order == "AB":
            m_base = run_single(compiler, base_file, baseline_root, scratch, base_env)
            m_cand = run_single(compiler, cand_file, candidate_root, scratch, cand_env)
        else:
            m_cand = run_single(compiler, cand_file, candidate_root, scratch, cand_env)
            m_base = run_single(compiler, base_file, baseline_root, scratch, base_env)
        results.append({
            "order": order,
            "baseline_ns": m_base["eval_ns"],
            "candidate_ns": m_cand["eval_ns"],
            "baseline_ms": m_base["eval_ms"],
            "candidate_ms": m_cand["eval_ms"],
            "baseline_wall_ms": round(m_base["wall_ms"], 2),
            "candidate_wall_ms": round(m_cand["wall_ms"], 2),
            "baseline_cpu_ms": round(m_base["cpu_ms"], 2),
            "candidate_cpu_ms": round(m_cand["cpu_ms"], 2),
            "baseline_rss_mib": m_base["rss_mib"],
            "candidate_rss_mib": m_cand["rss_mib"],
        })

    base_med_ns = float(statistics.median(r["baseline_ns"] for r in results))
    cand_med_ns = float(statistics.median(r["candidate_ns"] for r in results))
    deltas = [(r["candidate_ns"] - r["baseline_ns"]) / r["baseline_ns"] * 100.0 for r in results]
    med_delta = float(statistics.median(deltas))
    wins = sum(1 for r in results if r["candidate_ns"] < r["baseline_ns"])
    return {
        "workload": workload,
        "baseline_expr": baseline_expr,
        "candidate_expr": candidate_expr,
        "pairs": results,
        "baseline_median_ns": base_med_ns,
        "candidate_median_ns": cand_med_ns,
        "baseline_median_ms": base_med_ns / 1e6,
        "candidate_median_ms": cand_med_ns / 1e6,
        "median_delta_pct": med_delta,
        "speedup_x": (base_med_ns / cand_med_ns) if cand_med_ns > 0 else 0.0,
        "wins": wins,
        "total_pairs": pairs,
    }


def _resolve_root(explicit: Path | None) -> Path:
    if explicit is not None:
        return explicit.resolve()
    if (Path.cwd() / "lib").is_dir() and (Path.cwd() / "core").is_dir():
        return Path.cwd().resolve()
    return ROOT


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--compiler", type=Path, default=ROOT / ".disp-cache/native/disp")
    ap.add_argument("--root", type=Path, default=None, help="Shared repository/worktree root (default for baseline & candidate)")
    ap.add_argument("--baseline-root", type=Path, default=None, help="Pinned baseline repository/worktree root")
    ap.add_argument("--candidate-root", type=Path, default=None, help="Candidate repository/worktree root")
    ap.add_argument("--target", choices=("flat", "kernel"), default="kernel", help="Layer 1 baseline target")
    ap.add_argument("--candidate-module", default=None, help="Candidate module path under lib/**/*.disp")
    ap.add_argument("--candidate-symbol", default=None, help="Candidate checker export identifier")
    ap.add_argument("--binding-mode", choices=("parametric", "concrete"), default="concrete")
    ap.add_argument(
        "--preset",
        choices=("layer2_trie_small", "layer2_trie_scale", "layer2_trie_all"),
        default="layer2_trie_all",
    )
    ap.add_argument("--pairs", type=int, default=4, help="Strictly alternating AB/BA pairs per workload (>= 1)")
    ap.add_argument("--json", action="store_true", help="Emit machine-readable JSON output")
    args = ap.parse_args()

    _install_signal_handlers()
    if args.pairs < 1:
        print(f"--pairs must be >= 1, got {args.pairs}", file=sys.stderr)
        return 2

    compiler = args.compiler.resolve()
    if not compiler.is_file():
        print(f"missing compiler binary: {compiler}", file=sys.stderr)
        return 2

    default_root = _resolve_root(args.root)
    baseline_root = args.baseline_root.resolve() if args.baseline_root is not None else default_root
    candidate_root = args.candidate_root.resolve() if args.candidate_root is not None else default_root

    target_base_expr = "FlatK.check_cert" if args.target == "flat" else "K.check_cert"
    cand_module: str | None = None
    cand_expr: str | None = None
    if args.candidate_module is not None or args.candidate_symbol is not None:
        if not args.candidate_module or not args.candidate_symbol:
            print("--candidate-module and --candidate-symbol must be provided together", file=sys.stderr)
            return 2
        try:
            cand_module = _validate_candidate_module(args.candidate_module)
        except ValueError as exc:
            print(str(exc), file=sys.stderr)
            return 2
        if not DISP_IDENT_RE.match(args.candidate_symbol):
            print(f"invalid --candidate-symbol: {args.candidate_symbol!r}", file=sys.stderr)
            return 2
        cand_expr = (
            f"Cand.{args.candidate_symbol}({target_base_expr})"
            if args.binding_mode == "parametric"
            else f"Cand.{args.candidate_symbol}"
        )

    base_env = dict(os.environ)
    base_env.setdefault("DISP_MOD_CACHE", "1")
    cand_env = dict(os.environ)
    cand_env.setdefault("DISP_MOD_CACHE", "1")

    with tempfile.TemporaryDirectory(prefix="disp-l2-bench-") as td:
        scratch = Path(td)
        # Keep baseline cache strictly separate when baseline_root != candidate_root.
        if baseline_root != candidate_root:
            base_cache = scratch / "base-mod-cache"
            base_cache.mkdir()
            base_env["DISP_MOD_CACHE_DIR"] = str(base_cache)

        default_cand_sym = "F_trie_flat" if args.target == "flat" else "F_trie_prod"
        eff_cand_expr = cand_expr if cand_expr is not None else f"Trie.{default_cand_sym}"
        eff_base_expr = target_base_expr

        if args.preset == "layer2_trie_small":
            wl_main = "small_real" if args.target == "flat" else "small_real_prod"
            heldout = run_ab_ba_suite(
                compiler,
                workload=wl_main,
                baseline_expr=eff_base_expr,
                candidate_expr=eff_cand_expr,
                pairs=args.pairs,
                baseline_root=baseline_root,
                candidate_root=candidate_root,
                scratch=scratch,
                base_env=base_env,
                cand_env=cand_env,
                cand_module=cand_module,
            )
            shift = run_ab_ba_suite(
                compiler,
                workload="unseen_shift",
                baseline_expr=eff_base_expr,
                candidate_expr=eff_cand_expr,
                pairs=args.pairs,
                baseline_root=baseline_root,
                candidate_root=candidate_root,
                scratch=scratch,
                base_env=base_env,
                cand_env=cand_env,
                cand_module=cand_module,
            )
            payload = {
                "preset": args.preset,
                "target": args.target,
                "candidate_module": cand_module or "lib/checkers/trie_checker_e2e.disp",
                "candidate_symbol": args.candidate_symbol or default_cand_sym,
                "heldout_suite": heldout,
                "shift_suite": shift,
                "heldout_pairs": heldout["pairs"],
                "shift_pairs": shift["pairs"],
            }
        elif args.preset == "layer2_trie_scale":
            heldout = run_ab_ba_suite(
                compiler,
                workload="scale_256",
                baseline_expr=eff_base_expr,
                candidate_expr=eff_cand_expr,
                pairs=args.pairs,
                baseline_root=baseline_root,
                candidate_root=candidate_root,
                scratch=scratch,
                base_env=base_env,
                cand_env=cand_env,
                cand_module=cand_module,
            )
            shift = run_ab_ba_suite(
                compiler,
                workload="unseen_shift",
                baseline_expr=eff_base_expr,
                candidate_expr=eff_cand_expr,
                pairs=args.pairs,
                baseline_root=baseline_root,
                candidate_root=candidate_root,
                scratch=scratch,
                base_env=base_env,
                cand_env=cand_env,
                cand_module=cand_module,
            )
            payload = {
                "preset": args.preset,
                "target": args.target,
                "candidate_module": cand_module or "lib/checkers/trie_checker_e2e.disp",
                "candidate_symbol": args.candidate_symbol or default_cand_sym,
                "heldout_suite": heldout,
                "shift_suite": shift,
                "heldout_pairs": heldout["pairs"],
                "shift_pairs": shift["pairs"],
            }
        else:
            suites: list[dict[str, Any]] = []
            if cand_expr is not None or args.target == "kernel":
                wl_small = "small_real" if args.target == "flat" else "small_real_prod"
                specs = [
                    (wl_small, eff_base_expr, eff_cand_expr),
                    ("scale_4", eff_base_expr, eff_cand_expr),
                    ("scale_8", eff_base_expr, eff_cand_expr),
                    ("scale_16", eff_base_expr, eff_cand_expr),
                    ("scale_64", eff_base_expr, eff_cand_expr),
                    ("scale_128", eff_base_expr, eff_cand_expr),
                    ("scale_256", eff_base_expr, eff_cand_expr),
                    ("unseen_shift", eff_base_expr, eff_cand_expr),
                ]
            else:
                specs = [
                    ("small_real", "FlatK.check_cert", "Trie.F_trie_flat"),
                    ("small_real_prod", "K.check_cert", "Trie.F_trie_prod"),
                    ("scale_4", "FlatK.check_cert", "Trie.F_trie_flat"),
                    ("scale_8", "FlatK.check_cert", "Trie.F_trie_flat"),
                    ("scale_16", "FlatK.check_cert", "Trie.F_trie_flat"),
                    ("scale_64", "FlatK.check_cert", "Trie.F_trie_flat"),
                    ("scale_128", "FlatK.check_cert", "Trie.F_trie_flat"),
                    ("scale_256", "FlatK.check_cert", "Trie.F_trie_flat"),
                    ("scale_256", "K.check_cert", "Trie.F_trie_flat"),
                    ("scale_256", "FlatK.check_cert", "Trie.F_trie_flat_d3"),
                    ("scale_256", "FlatK.check_cert", "Trie.F_trie_flat_h5"),
                    ("unseen_shift", "FlatK.check_cert", "Trie.F_trie_flat"),
                ]
            for wl, base_e, cand_e in specs:
                suites.append(
                    run_ab_ba_suite(
                        compiler,
                        workload=wl,
                        baseline_expr=base_e,
                        candidate_expr=cand_e,
                        pairs=args.pairs,
                        baseline_root=baseline_root,
                        candidate_root=candidate_root,
                        scratch=scratch,
                        base_env=base_env,
                        cand_env=cand_env,
                        cand_module=cand_module if "Cand." in cand_e else None,
                    )
                )
            heldout = next(
                s
                for s in suites
                if s["workload"] == "scale_256" and s["baseline_expr"] == eff_base_expr and s["candidate_expr"] == eff_cand_expr
            )
            shift = next(
                s
                for s in suites
                if s["workload"] == "unseen_shift" and s["baseline_expr"] == eff_base_expr and s["candidate_expr"] == eff_cand_expr
            )
            payload = {
                "preset": args.preset,
                "target": args.target,
                "candidate_module": cand_module or "lib/checkers/trie_checker_e2e.disp",
                "candidate_symbol": args.candidate_symbol or default_cand_sym,
                "suites": suites,
                "heldout_pairs": heldout["pairs"],
                "shift_pairs": shift["pairs"],
            }

    if args.json:
        print(json.dumps(payload, indent=2))
    else:
        rows = payload.get("suites") or [payload["heldout_suite"], payload["shift_suite"]]
        print(f"{'Workload':<16} {'Baseline':<15} {'Candidate':<24} {'Base ms':>9} {'Cand ms':>9} {'Delta':>9} {'Speedup':>8} {'Wins':>6}")
        print("-" * 104)
        for s in rows:
            print(
                f"{s['workload']:<16} {s['baseline_expr']:<15} {s['candidate_expr']:<24} "
                f"{s['baseline_median_ms']:>9.2f} {s['candidate_median_ms']:>9.2f} "
                f"{s['median_delta_pct']:>+8.2f}% {s['speedup_x']:>7.2f}x {s['wins']}/{s['total_pairs']}"
            )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
