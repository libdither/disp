#!/usr/bin/env python
"""Bracketed AB/BA benchmark for Layer 2 `TrieEnv` checker (`lib/theories/trie_checker_e2e.disp`).

Compares Layer 1 `core/min_kernel.disp` (`Min.check_cert`), Layer 2 `TrieEnv` (`F_trie_min`,
`F_trie_min_d3`, `F_trie_min_h5`, `F_trie_prod`), and legacy `core/kernel.disp` (`K.check_cert`)
under alternating AB/BA process pairs (each invocation runs in a fresh memory-capped process
with its own clean `APPLY_MEMO` table and heap, measuring pure in-process checker evaluation
time via `IO.monotonic_ns` with anti-hoisting guards alongside `os.wait4` wall/CPU/RSS).

Workloads:
  - `small_real`:      6 real production certs (`nat_add`, `add_rhs`, `ack`, `reuse_left`, `tr_add`, `tr_ack`)
                       translated via `Prod.D_prod` onto Layer 1 `core/min_kernel.disp`.
  - `small_real_prod`: Same 6 real production certs checked directly by `K.check_cert` vs `Trie.F_trie_prod`.
  - `scale_<N>`:       `N` flat dependency certs exporting `LTyped` facts (`1..N : Min.Any`) queried
                       oldest-first via `N` `PureOp.Cut` + `PureOp.Check(0)` lookups (isolates O(N^2)
                       flat-log scans vs hash-trie + bucketed lookup scaling and break-even N*).
  - `unseen_shift`:    128 flat dependency certs with compound pair keys `(k, (k, t))` (disjoint key shape
                       from sequential unary Nats for Phase E strict <= 0% shift gating).

Presets (used both interactively and by `scripts/rsi/checker_gate.py --profile checker`):
  - `layer2_trie_small`: heldout = `small_real`, shift = `unseen_shift`
  - `layer2_trie_scale`: heldout = `scale_256`, shift = `unseen_shift`
  - `layer2_trie_all`:   full suite (small_real + small_real_prod + N=16,64,128,256 + unseen_shift + depth/hash A/B)
"""

from __future__ import annotations

import argparse
import json
import os
from pathlib import Path
import statistics
import subprocess
import sys
import tempfile
import threading
import time
from typing import Any

ROOT = Path(__file__).resolve().parents[1]


def _make_harness_source(workload: str, checker_expr: str, reps: int) -> str:
    """Generate a self-contained Disp `run` driver measuring pure checker eval time via `IO.monotonic_ns`."""
    uses_k = ("K." in checker_expr) or workload.startswith("scale_") or workload == "unseen_shift"
    uses_trie = "Trie." in checker_expr
    uses_bench = workload in ("small_real", "small_real_prod")
    uses_prod = workload == "small_real"

    imports = [
        '// Generated benchmark driver for Layer 2 TrieEnv checker.',
        'open use "lib/surface.disp"',
        'open use raw "lib/raw_util.disp"',
        'open use raw "lib/io.disp"',
        'let Min := use raw "core/min_kernel.disp"',
    ]
    if uses_k:
        imports.append('let K := use "core/kernel.disp"')
    if uses_bench:
        imports.append('let Bench := use "lib/theories/rule_elim_bench.disp"')
    if uses_prod:
        imports.append('let Prod := use "lib/theories/prod_translator.disp"')
    if uses_trie:
        imports.append('let Trie := use "lib/theories/trie_checker_e2e.disp"')
    imports.append("let eff_bind := IO.bind")
    imports.append("")
    imports.append("let rec check_all := {f, xs} =>")
    imports.append("\tif (xs.is_nil) { true }")
    imports.append("\telse { f(xs.head) && check_all(f, xs.tail) }")
    imports.append("")
    imports.append("let rec repeat_check := {n, f, x} =>")
    imports.append("\tif (is_zero(n)) { true }")
    imports.append("\telse { f(x) && repeat_check(nat_pred(n), f, x) }")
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
let run_one := {{xs}} => check_all(chk, xs)

main := {{
\tstart <- IO.monotonic_ns
\tlet xs := if (start.is_nil) {{ [] }} else {{ certs }}
\tlet ok := repeat_check({reps}, run_one, xs)
\tif (ok) {{
\t\tstop <- IO.monotonic_ns
\t\tIO.print(raw_str_concat(["BENCH ", start, " ", stop]))
\t}} else {{
\t\t_ <- IO.eprint("FAIL")
\t\tIO.exit(1)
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
let run_one := {{xs}} => check_all(chk, xs)

main := {{
\tstart <- IO.monotonic_ns
\tlet xs := if (start.is_nil) {{ [] }} else {{ certs }}
\tlet ok := repeat_check({reps}, run_one, xs)
\tif (ok) {{
\t\tstop <- IO.monotonic_ns
\t\tIO.print(raw_str_concat(["BENCH ", start, " ", stop]))
\t}} else {{
\t\t_ <- IO.eprint("FAIL")
\t\tIO.exit(1)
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
\t\tlet c := (K.ROW_BASE, [], Min.Any, cur, Min.eff_op((0, 16), t))
\t\tcons(c, mk_nat_deps(nat_pred(n), succ(cur)))
\t}}

let p_check0 := Min.eff_op((0, 0), t)
let p_done := Min.eff_op((0, 16), t)

let rec mk_nat_cut_pf := {{q, cur}} =>
\tif (is_zero(q)) {{ p_done }}
\telse {{ Min.eff_op((4, (Min.Any, cur)), (p_check0, mk_nat_cut_pf(nat_pred(q), succ(cur)))) }}

let query_cert := (
\tK.ROW_BASE,
\tmk_nat_deps({n_deps}, 1),
\tMin.Unit,
\tt,
\tmk_nat_cut_pf({q_queries}, 1)
)

let chk := {checker_expr}
main := {{
\tstart <- IO.monotonic_ns
\tlet g := if (start.is_nil) {{ t }} else {{ query_cert }}
\tlet ok := repeat_check({reps}, chk, g)
\tif (ok) {{
\t\tstop <- IO.monotonic_ns
\t\tIO.print(raw_str_concat(["BENCH ", start, " ", stop]))
\t}} else {{
\t\t_ <- IO.eprint("FAIL")
\t\tIO.exit(1)
\t}}
}}
"""
    elif workload == "unseen_shift":
        body = f"""
let rec mk_compound_deps := {{n, cur}} =>
\tif (is_zero(n)) {{ [] }}
\telse {{
\t\tlet c := (K.ROW_BASE, [], Min.Any, (cur, (cur, t)), Min.eff_op((0, 16), t))
\t\tcons(c, mk_compound_deps(nat_pred(n), succ(cur)))
\t}}

let p_check0 := Min.eff_op((0, 0), t)
let p_done := Min.eff_op((0, 16), t)

let rec mk_compound_cut_pf := {{q, cur}} =>
\tif (is_zero(q)) {{ p_done }}
\telse {{ Min.eff_op((4, (Min.Any, (cur, (cur, t)))), (p_check0, mk_compound_cut_pf(nat_pred(q), succ(cur)))) }}

let shift_cert := (
\tK.ROW_BASE,
\tmk_compound_deps(128, 1),
\tMin.Unit,
\tt,
\tmk_compound_cut_pf(128, 1)
)

let chk := {checker_expr}
main := {{
\tstart <- IO.monotonic_ns
\tlet g := if (start.is_nil) {{ t }} else {{ shift_cert }}
\tlet ok := repeat_check({reps}, chk, g)
\tif (ok) {{
\t\tstop <- IO.monotonic_ns
\t\tIO.print(raw_str_concat(["BENCH ", start, " ", stop]))
\t}} else {{
\t\t_ <- IO.eprint("FAIL")
\t\tIO.exit(1)
\t}}
}}
"""
    else:
        raise ValueError(f"unknown workload: {workload}")
    return header + body


def _parse_bench_eval_ms(stdout_text: str) -> float:
    for ln in reversed(stdout_text.splitlines()):
        parts = ln.strip().split()
        if len(parts) == 3 and parts[0] == "BENCH":
            t0 = int(parts[1])
            t1 = int(parts[2])
            if t1 > t0:
                return (t1 - t0) / 1e6
            raise RuntimeError(f"non-positive BENCH interval: {ln!r}")
    raise RuntimeError(f"missing BENCH timestamp line in stdout: {stdout_text[-500:]!r}")


def run_single(
    compiler: Path,
    harness_path: Path,
    work_root: Path,
    scratch: Path,
    env: dict[str, str],
    timeout_s: int = 120,
) -> dict[str, float]:
    out_path = scratch / f"{harness_path.stem}.stdout"
    err_path = scratch / f"{harness_path.stem}.stderr"
    t0 = time.monotonic()
    with out_path.open("w+", encoding="utf-8") as fout, err_path.open("w+", encoding="utf-8") as ferr:
        proc = subprocess.Popen(
            [str(compiler), "run", str(harness_path)],
            cwd=work_root,
            env=env,
            stdout=fout,
            stderr=ferr,
            text=True,
        )
        timed_out = False

        def _on_timeout() -> None:
            nonlocal timed_out
            timed_out = True
            try:
                proc.kill()
            except OSError:
                pass

        timer = threading.Timer(timeout_s, _on_timeout)
        timer.start()
        try:
            _, status, usage = os.wait4(proc.pid, 0)
            rc = os.waitstatus_to_exitcode(status)
        except Exception:
            proc.kill()
            raise
        finally:
            timer.cancel()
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
    eval_ms = _parse_bench_eval_ms(out)
    return {
        "eval_ms": round(eval_ms, 2),
        "wall_ms": round(wall_ms, 2),
        "cpu_ms": round(cpu_ms, 2),
        "rss_mib": round(usage.ru_maxrss / 1024.0, 1),
    }


def run_ab_ba_suite(
    compiler: Path,
    *,
    workload: str,
    baseline_expr: str,
    candidate_expr: str,
    pairs: int,
    reps: int,
    work_root: Path,
    scratch: Path,
    env: dict[str, str],
) -> dict[str, Any]:
    base_file = scratch / f"{workload}_base.disp"
    cand_file = scratch / f"{workload}_cand.disp"
    base_file.write_text(_make_harness_source(workload, baseline_expr, reps), encoding="utf-8")
    cand_file.write_text(_make_harness_source(workload, candidate_expr, reps), encoding="utf-8")

    # Warm module cache once for both drivers so timed pairs measure runtime checking, not cache population.
    run_single(compiler, base_file, work_root, scratch, env)
    run_single(compiler, cand_file, work_root, scratch, env)

    results: list[dict[str, Any]] = []
    for i in range(pairs):
        order = "AB" if (i % 2 == 0) else "BA"
        if order == "AB":
            m_base = run_single(compiler, base_file, work_root, scratch, env)
            m_cand = run_single(compiler, cand_file, work_root, scratch, env)
        else:
            m_cand = run_single(compiler, cand_file, work_root, scratch, env)
            m_base = run_single(compiler, base_file, work_root, scratch, env)
        results.append({
            "order": order,
            "baseline_ms": m_base["eval_ms"],
            "candidate_ms": m_cand["eval_ms"],
            "baseline_wall_ms": m_base["wall_ms"],
            "candidate_wall_ms": m_cand["wall_ms"],
            "baseline_cpu_ms": m_base["cpu_ms"],
            "candidate_cpu_ms": m_cand["cpu_ms"],
            "baseline_rss_mib": m_base["rss_mib"],
            "candidate_rss_mib": m_cand["rss_mib"],
        })

    base_med = statistics.median(r["baseline_ms"] for r in results)
    cand_med = statistics.median(r["candidate_ms"] for r in results)
    deltas = [(r["candidate_ms"] - r["baseline_ms"]) / r["baseline_ms"] * 100.0 for r in results]
    med_delta = statistics.median(deltas)
    wins = sum(1 for r in results if r["candidate_ms"] < r["baseline_ms"])
    return {
        "workload": workload,
        "baseline_expr": baseline_expr,
        "candidate_expr": candidate_expr,
        "pairs": results,
        "baseline_median_ms": round(base_med, 2),
        "candidate_median_ms": round(cand_med, 2),
        "median_delta_pct": round(med_delta, 2),
        "speedup_x": round(base_med / cand_med, 3) if cand_med > 0 else 0.0,
        "wins": wins,
        "total_pairs": pairs,
    }


def main() -> int:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--compiler", type=Path, default=ROOT / ".disp-cache/native/disp")
    ap.add_argument(
        "--root",
        type=Path,
        default=None,
        help="Repository/worktree root to benchmark (defaults to cwd if it contains lib/ & core/, else script repo root)",
    )
    ap.add_argument(
        "--preset",
        choices=("layer2_trie_small", "layer2_trie_scale", "layer2_trie_all"),
        default="layer2_trie_all",
    )
    ap.add_argument("--pairs", type=int, default=4, help="Alternating AB/BA pairs per workload")
    ap.add_argument("--reps", type=int, default=1, help="Repetitions per subprocess")
    ap.add_argument("--json", action="store_true", help="Emit machine-readable JSON output")
    args = ap.parse_args()

    compiler = args.compiler.resolve()
    if not compiler.is_file():
        print(f"missing compiler binary: {compiler}", file=sys.stderr)
        return 2

    if args.root is not None:
        work_root = args.root.resolve()
    elif (Path.cwd() / "lib").is_dir() and (Path.cwd() / "core").is_dir():
        work_root = Path.cwd().resolve()
    else:
        work_root = ROOT

    env = dict(os.environ)
    env["DISP_ROOT"] = str(work_root)
    env.setdefault("DISP_MOD_CACHE", "1")

    with tempfile.TemporaryDirectory(prefix="disp-l2-bench-") as td:
        scratch = Path(td)
        if args.preset == "layer2_trie_small":
            heldout = run_ab_ba_suite(
                compiler,
                workload="small_real",
                baseline_expr="Min.check_cert",
                candidate_expr="Trie.F_trie_min",
                pairs=args.pairs,
                reps=args.reps,
                work_root=work_root,
                scratch=scratch,
                env=env,
            )
            shift = run_ab_ba_suite(
                compiler,
                workload="unseen_shift",
                baseline_expr="Min.check_cert",
                candidate_expr="Trie.F_trie_min",
                pairs=args.pairs,
                reps=args.reps,
                work_root=work_root,
                scratch=scratch,
                env=env,
            )
            payload = {
                "preset": args.preset,
                "heldout_suite": heldout,
                "shift_suite": shift,
                "heldout_pairs": heldout["pairs"],
                "shift_pairs": shift["pairs"],
            }
        elif args.preset == "layer2_trie_scale":
            heldout = run_ab_ba_suite(
                compiler,
                workload="scale_256",
                baseline_expr="Min.check_cert",
                candidate_expr="Trie.F_trie_min",
                pairs=args.pairs,
                reps=args.reps,
                work_root=work_root,
                scratch=scratch,
                env=env,
            )
            shift = run_ab_ba_suite(
                compiler,
                workload="unseen_shift",
                baseline_expr="Min.check_cert",
                candidate_expr="Trie.F_trie_min",
                pairs=args.pairs,
                reps=args.reps,
                work_root=work_root,
                scratch=scratch,
                env=env,
            )
            payload = {
                "preset": args.preset,
                "heldout_suite": heldout,
                "shift_suite": shift,
                "heldout_pairs": heldout["pairs"],
                "shift_pairs": shift["pairs"],
            }
        else:
            suites: list[dict[str, Any]] = []
            specs = [
                ("small_real", "Min.check_cert", "Trie.F_trie_min"),
                ("small_real_prod", "K.check_cert", "Trie.F_trie_prod"),
                ("scale_4", "Min.check_cert", "Trie.F_trie_min"),
                ("scale_8", "Min.check_cert", "Trie.F_trie_min"),
                ("scale_16", "Min.check_cert", "Trie.F_trie_min"),
                ("scale_64", "Min.check_cert", "Trie.F_trie_min"),
                ("scale_128", "Min.check_cert", "Trie.F_trie_min"),
                ("scale_256", "Min.check_cert", "Trie.F_trie_min"),
                ("scale_256", "K.check_cert", "Trie.F_trie_min"),
                ("scale_256", "Min.check_cert", "Trie.F_trie_min_d3"),
                ("scale_256", "Min.check_cert", "Trie.F_trie_min_h5"),
                ("unseen_shift", "Min.check_cert", "Trie.F_trie_min"),
            ]
            for wl, base_e, cand_e in specs:
                suites.append(
                    run_ab_ba_suite(
                        compiler,
                        workload=wl,
                        baseline_expr=base_e,
                        candidate_expr=cand_e,
                        pairs=args.pairs,
                        reps=args.reps,
                        work_root=work_root,
                        scratch=scratch,
                        env=env,
                    )
                )
            heldout = next(
                s
                for s in suites
                if s["workload"] == "scale_256"
                and s["baseline_expr"] == "Min.check_cert"
                and s["candidate_expr"] == "Trie.F_trie_min"
            )
            shift = next(s for s in suites if s["workload"] == "unseen_shift")
            payload = {
                "preset": args.preset,
                "suites": suites,
                "heldout_pairs": heldout["pairs"],
                "shift_pairs": shift["pairs"],
            }

    if args.json:
        print(json.dumps(payload, indent=2))
    else:
        rows = payload.get("suites") or [payload["heldout_suite"], payload["shift_suite"]]
        print(f"{'Workload':<16} {'Baseline':<15} {'Candidate':<18} {'Base ms':>9} {'Cand ms':>9} {'Delta':>9} {'Speedup':>8} {'Wins':>6}")
        print("-" * 98)
        for s in rows:
            print(
                f"{s['workload']:<16} {s['baseline_expr']:<15} {s['candidate_expr']:<18} "
                f"{s['baseline_median_ms']:>9.2f} {s['candidate_median_ms']:>9.2f} "
                f"{s['median_delta_pct']:>+8.2f}% {s['speedup_x']:>7.2f}x {s['wins']}/{s['total_pairs']}"
            )
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
