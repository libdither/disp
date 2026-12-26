#!/usr/bin/env python
"""Build, SHA-256 verify, and measure ordinary-Disp CLBG benchmarks (zero staged/x86 DSL)."""

import argparse
import gzip
import hashlib
import json
import os
from pathlib import Path
import re
import shutil
import statistics
import subprocess
import sys
import tempfile
import time

ROOT = Path(__file__).resolve().parents[1]
BENCH_DIR = ROOT / "bench/clbg_ordinary"
GAMES_PATH = ROOT / "bench/games/games.json"
MEASURE_SRC = ROOT / "scripts/measure-elf.c"
GAMES = json.loads(GAMES_PATH.read_text())
TASKS = list(GAMES.keys())
# Fast-smoke overrides for heavy software-FP numeric tasks (exact SHA-256 verified against gcc -O3 controls).
SMOKE_OVERRIDES = {
    "mandelbrot": {"arg": "40", "sha256": "a6dc38c324fc326309e2b9ca633d012f4f4b737fd813014e97f26f2a2229379e"},
    "nbody": {"arg": "100", "sha256": None},
    "spectralnorm": {"arg": "20", "sha256": None},
}


def find_cc():
    for name in ("cc", "gcc", "clang"):
        found = shutil.which(name)
        if found:
            return found
    return None


def compile_measure_helper(tmp: Path) -> Path | None:
    cc = find_cc()
    if cc is None:
        return None
    out = tmp / "measure-elf"
    subprocess.run([cc, "-O2", "-o", str(out), str(MEASURE_SRC)], check=True)
    return out


def gzip_bytes(path: Path) -> int:
    return len(gzip.compress(path.read_bytes(), compresslevel=9, mtime=0))


def build_task(compiler: Path, name: str, out: Path, mode: str, no_x86_opt: bool,
               str_arg: str | None, timeout_s: int) -> tuple[float, int, int]:
    src = BENCH_DIR / f"{name}.disp"
    cmd = [str(compiler), "build", "--raw", f"--mode={mode}", "-o", str(out)]
    if no_x86_opt:
        cmd.append("--no-x86-opt")
    if mode == "str":
        cmd.extend(["--entry=solve"])
        if str_arg is not None:
            cmd.append(f"--arg={str_arg}")
    cmd.append(str(src))
    env = dict(os.environ, DISP_ROOT=str(ROOT))
    t0 = time.monotonic()
    p = subprocess.run(cmd, cwd=ROOT, env=env, capture_output=True, text=True, timeout=timeout_s)
    elapsed_ms = (time.monotonic() - t0) * 1000.0
    if p.returncode != 0:
        raise RuntimeError(f"build failed for {name} (rc={p.returncode}): {p.stderr.strip() or p.stdout.strip()}")
    m = re.search(r"(\d+)\s+@x86 views", p.stdout)
    nviews = int(m.group(1)) if m else 0
    if mode == "io" and nviews < 1:
        raise RuntimeError(f"{name}: --mode=io built with 0 @x86 views ({p.stdout.strip()})")
    return elapsed_ms, out.stat().st_size, nviews


def verify_output(exe: Path, arg: str | None, stdin_bytes: bytes, expected_sha: str | None, timeout_s: int) -> tuple[bytes, float]:
    cmd = [str(exe)]
    if arg is not None:
        cmd.append(arg)
    t0 = time.monotonic()
    p = subprocess.run(cmd, input=stdin_bytes, capture_output=True, timeout=timeout_s)
    elapsed_s = time.monotonic() - t0
    if p.returncode != 0:
        raise RuntimeError(f"run failed for {exe.name} (rc={p.returncode}): {p.stderr[:200]!r}")
    got = hashlib.sha256(p.stdout).hexdigest()
    if expected_sha is not None and got != expected_sha:
        raise ValueError(f"{exe.name}: stdout SHA-256 {got}, expected {expected_sha}")
    return p.stdout, elapsed_s


def measure_task(helper: Path | None, exe: Path, arg: str | None, stdin_path: Path | None,
                 reps: int, warmups: int, timeout_s: int) -> dict:
    total_timeout = timeout_s * max(1, reps + warmups)
    if helper is not None:
        cmd = [
            str(helper),
            str(reps),
            str(warmups),
            str(stdin_path) if stdin_path is not None else "",
            arg or "",
            str(exe),
        ]
        p = subprocess.run(cmd, capture_output=True, text=True, check=True, timeout=total_timeout)
        wall_ms, rss_kb, cpu_ms = [], [], []
        for line in p.stdout.strip().splitlines():
            w_ns, rss, c_us = (int(tok) for tok in line.split())
            wall_ms.append(w_ns / 1e6)
            rss_kb.append(rss)
            cpu_ms.append(c_us / 1e3)
        return {
            "wall_ms": statistics.median(wall_ms),
            "cpu_ms": statistics.median(cpu_ms),
            "rss_mb": max(rss_kb) / 1024.0,
            "samples": reps,
        }
    # Pure-Python fallback when no C compiler is on PATH.
    stdin_bytes = stdin_path.read_bytes() if stdin_path is not None else b""
    cmd = [str(exe)] + ([arg] if arg is not None else [])
    wall_ms = []
    for i in range(-warmups, reps):
        t0 = time.perf_counter_ns()
        subprocess.run(cmd, input=stdin_bytes, stdout=subprocess.DEVNULL, check=True, timeout=timeout_s)
        if i >= 0:
            wall_ms.append((time.perf_counter_ns() - t0) / 1e6)
    return {
        "wall_ms": statistics.median(wall_ms),
        "cpu_ms": None,
        "rss_mb": None,
        "samples": reps,
    }


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("compiler", type=Path, help="native Disp compiler binary")
    parser.add_argument("--only", nargs="+", choices=TASKS, help="subset of CLBG tasks to run")
    parser.add_argument("--mode", choices=("io", "str"), default="io", help="Disp build mode (default: io)")
    parser.add_argument("--profile", choices=("small", "smoke"), default="small",
                        help="input profile: small (exact games.json sizes) or smoke (faster numeric N)")
    parser.add_argument("--no-x86-opt", action="store_true", help="disable x86 pseudo-IR optimization + validation")
    parser.add_argument("--reps", type=int, default=3, help="timed repetitions for fast tasks (default: 3)")
    parser.add_argument("--warmups", type=int, default=1, help="warmup runs for fast tasks (default: 1)")
    parser.add_argument("--timeout", type=int, default=600, help="per-build / per-run timeout in seconds (default: 600)")
    parser.add_argument("--verify-only", action="store_true", help="build and SHA-256 verify without timing reps")
    parser.add_argument("--json", type=Path, help="write structured JSON summary to PATH")
    args = parser.parse_args()

    compiler = args.compiler.resolve()
    names = args.only or TASKS
    need_fasta = any("stdin" in GAMES[n] for n in names)

    with tempfile.TemporaryDirectory(prefix="clbg-ordinary-") as td:
        tmp = Path(td)
        helper = None if args.verify_only else compile_measure_helper(tmp)
        stdin_files: dict[int, Path] = {}
        fasta_cache: dict[int, bytes] = {}

        if need_fasta:
            fasta_n = GAMES["fasta"]["small"]
            fasta_bin = tmp / "fasta_gen"
            str_arg = str(fasta_n) if args.mode == "str" else None
            build_task(compiler, "fasta", fasta_bin, args.mode, args.no_x86_opt, str_arg, args.timeout)
            run_arg = None if args.mode == "str" else str(fasta_n)
            fasta_out, _ = verify_output(fasta_bin, run_arg, b"", GAMES["fasta"]["stdout"]["small"], args.timeout)
            fasta_cache[fasta_n] = fasta_out
            p = tmp / f"fasta_{fasta_n}.txt"
            p.write_bytes(fasta_out)
            stdin_files[fasta_n] = p

        rows = []
        hdr = f"{'task':14} {'views':>5} {'build_ms':>9} {'elf_KB':>8} {'gz_B':>6} {'cpu_ms':>9} {'wall_ms':>9} {'rss_MB':>7}  sha256"
        print(hdr, flush=True)
        for name in names:
            spec = GAMES[name]
            ov = SMOKE_OVERRIDES.get(name) if args.profile == "smoke" else None
            expected_sha = ov["sha256"] if ov is not None else spec["stdout"]["small"]
            cli_arg = ov["arg"] if ov is not None else (str(spec["small"]) if spec["small"] is not None else None)
            stdin_n = spec.get("stdin", {}).get("small")
            stdin_path = stdin_files.get(stdin_n) if stdin_n is not None else None
            stdin_bytes = fasta_cache.get(stdin_n, b"") if stdin_n is not None else b""

            if args.mode == "str" and stdin_n is not None:
                # Pass small stdin text as --arg for --mode=str comparison runs.
                str_arg = stdin_bytes.decode("latin1")
                run_arg = None
                run_stdin_bytes = b""
                run_stdin_path = None
            elif args.mode == "str":
                str_arg = cli_arg
                run_arg = None
                run_stdin_bytes = b""
                run_stdin_path = None
            else:
                str_arg = None
                run_arg = cli_arg
                run_stdin_bytes = stdin_bytes
                run_stdin_path = stdin_path

            exe = tmp / name
            build_ms, elf_bytes, nviews = build_task(
                compiler, name, exe, args.mode, args.no_x86_opt, str_arg, args.timeout
            )
            out_bytes, verify_s = verify_output(exe, run_arg, run_stdin_bytes, expected_sha, args.timeout)
            got_sha = hashlib.sha256(out_bytes).hexdigest()
            eff_reps = 1 if verify_s >= 5.0 else args.reps
            eff_warmups = 0 if verify_s >= 5.0 else args.warmups
            metrics = (
                {"wall_ms": None, "cpu_ms": None, "rss_mb": None, "samples": 0}
                if args.verify_only
                else measure_task(helper, exe, run_arg, run_stdin_path, eff_reps, eff_warmups, args.timeout)
            )
            gz = gzip_bytes(BENCH_DIR / f"{name}.disp")
            row = {
                "task": name,
                "mode": args.mode,
                "profile": args.profile,
                "x86_opt": not args.no_x86_opt,
                "views": nviews,
                "build_ms": round(build_ms, 2),
                "elf_bytes": elf_bytes,
                "gz_bytes": gz,
                "cpu_ms": round(metrics["cpu_ms"], 3) if metrics["cpu_ms"] is not None else None,
                "wall_ms": round(metrics["wall_ms"], 3) if metrics["wall_ms"] is not None else None,
                "rss_mb": round(metrics["rss_mb"], 2) if metrics["rss_mb"] is not None else None,
                "samples": metrics["samples"],
                "sha256": got_sha,
            }
            rows.append(row)
            cpu_s = f"{row['cpu_ms']:9.2f}" if row["cpu_ms"] is not None else f"{'-':>9}"
            wall_s = f"{row['wall_ms']:9.2f}" if row["wall_ms"] is not None else f"{'-':>9}"
            rss_s = f"{row['rss_mb']:7.2f}" if row["rss_mb"] is not None else f"{'-':>7}"
            print(
                f"{name:14} {nviews:5d} {build_ms:9.1f} {elf_bytes/1024:8.1f} {gz:6d} {cpu_s} {wall_s} {rss_s}  OK",
                flush=True,
            )

        if args.json:
            args.json.write_text(json.dumps({"mode": args.mode, "x86_opt": not args.no_x86_opt, "tasks": rows}, indent=2) + "\n")
    print(f"clbg-ordinary: {len(rows)}/{len(names)} verified OK (mode={args.mode}, x86_opt={not args.no_x86_opt})")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
