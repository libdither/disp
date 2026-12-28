#!/usr/bin/env python
"""Build, SHA-256 verify, and measure pure ordinary-Disp CLBG benchmarks (zero staged/x86 DSL).

Default mode runs all 10 CLBG benchmarks in `bench/clbg/` at `--profile=small`.
`--status-artifact=website/static/benchmarks/native.json` runs the full alternating
paired Disp-vs-official-4-core-CLBG-gcc suite (helloworld + 10 CLBG tasks) for `/status`.
"""

import argparse
import concurrent.futures
import datetime
import gzip
import hashlib
import html
import json
import os
from pathlib import Path
import platform
import re
import shlex
import shutil
import statistics
import subprocess
import sys
import tempfile
import time
import urllib.request

ROOT = Path(__file__).resolve().parents[1]
BENCH_DIR = ROOT / "bench/clbg"
GAMES_PATH = ROOT / "bench/clbg/games.json"
MEASURE_SRC = ROOT / "scripts/measure-elf.c"
NATIVE_MEAS_TS = ROOT / "website/src/lib/status/native-measurements.ts"
HELLOWORLD_SRC = ROOT / "lib/bench/helloworld.disp"
GAMES = json.loads(GAMES_PATH.read_text())
TASKS = list(GAMES.keys())

CLBG_UPSTREAM = "https://salsa.debian.org/benchmarksgame-team/benchmarksgame.git"
CLBG_REV = "40296663ed350d5fe4a6ab5e367bab61cb77c219"
KHASH_URL = "https://raw.githubusercontent.com/attractivechaos/klib/97a0fcb790b43b9e5da8994f4671021fec036f19/khash.h"
KHASH_SHA = "4582c7fd4b98f61339ce677bb1daa7a45a53075b112a494a335525c4bda72074"
CLBG_OPENMP = {"binarytrees", "knucleotide", "mandelbrot", "regexredux", "spectralnorm"}
CLBG_PARALLEL = CLBG_OPENMP | {"fannkuchredux", "revcomp"}
CLBG_C_THREADS = 4

# Fast-smoke overrides for heavy software-FP numeric tasks (exact SHA-256 verified against gcc -O3 controls).
SMOKE_OVERRIDES = {
    "mandelbrot": {"arg": "40", "sha256": "a6dc38c324fc326309e2b9ca633d012f4f4b737fd813014e97f26f2a2229379e"},
    "nbody": {"arg": "100", "sha256": None},
    "spectralnorm": {"arg": "20", "sha256": None},
}

# Canonical status-page workloads: compute-dominated sizes (>93% compute in Disp, exact byte-for-byte
# stdout parity against the pinned official 4-core CLBG gcc submissions in bench/clbg/games.json).
STATUS_WORKLOADS = [
    {"key": "helloworld", "name": "helloworld", "category": "startup", "isClbg": False,
     "sourceFile": "lib/bench/helloworld.disp", "params": "fresh process", "cliArg": "", "stdinN": None, "cWorkers": 1},
    {"key": "fannkuchredux", "name": "fannkuch-redux", "category": "numeric", "isClbg": True,
     "sourceFile": "bench/clbg/fannkuchredux.disp", "params": "N=9 (362k perms)", "cliArg": "9", "stdinN": None, "cWorkers": 4},
    {"key": "pidigits", "name": "pidigits", "category": "numeric", "isClbg": True,
     "sourceFile": "bench/clbg/pidigits.disp", "params": "150 digits", "cliArg": "150", "stdinN": None, "cWorkers": 1},
    {"key": "mandelbrot", "name": "mandelbrot", "category": "numeric", "isClbg": True,
     "sourceFile": "bench/clbg/mandelbrot.disp", "params": "1600×1600 PBM", "cliArg": "1600", "stdinN": None, "cWorkers": 4},
    {"key": "spectralnorm", "name": "spectral-norm", "category": "numeric", "isClbg": True,
     "sourceFile": "bench/clbg/spectralnorm.disp", "params": "N=200 (10 iterations)", "cliArg": "200", "stdinN": None, "cWorkers": 4},
    {"key": "nbody", "name": "n-body", "category": "numeric", "isClbg": True,
     "sourceFile": "bench/clbg/nbody.disp", "params": "5,000 steps", "cliArg": "5000", "stdinN": None, "cWorkers": 1},
    {"key": "fasta", "name": "fasta", "category": "text-io", "isClbg": True,
     "sourceFile": "bench/clbg/fasta.disp", "params": "N=50,000 (510 KB)", "cliArg": "50000", "stdinN": None, "cWorkers": 1},
    {"key": "binarytrees", "name": "binary-trees", "category": "allocation", "isClbg": True,
     "sourceFile": "bench/clbg/binarytrees.disp", "params": "depth=12", "cliArg": "12", "stdinN": None, "cWorkers": 4},
    {"key": "revcomp", "name": "reverse-complement", "category": "text-io", "isClbg": True,
     "sourceFile": "bench/clbg/revcomp.disp", "params": "1.02 MB FASTA", "cliArg": "", "stdinN": 100000, "cWorkers": 4},
    {"key": "knucleotide", "name": "k-nucleotide", "category": "text-io", "isClbg": True,
     "sourceFile": "bench/clbg/knucleotide.disp", "params": "102 KB FASTA (50k bp)", "cliArg": "", "stdinN": 10000, "cWorkers": 4},
    {"key": "regexredux", "name": "regex-redux", "category": "text-io", "isClbg": True,
     "sourceFile": "bench/clbg/regexredux.disp", "params": "254 KB FASTA (9 patterns, 5 subs)", "cliArg": "", "stdinN": 25000, "cWorkers": 4},
]


def sha256_bytes(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def find_cc():
    for name in ("gcc", "cc", "clang"):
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
               str_arg: str | None, timeout_s: int, src: Path | None = None,
               raw: bool = True, require_views: bool | None = None) -> tuple[float, int, int]:
    src_path = src or (BENCH_DIR / f"{name}.disp")
    cmd = [str(compiler), "build"]
    if raw:
        cmd.append("--raw")
    cmd.extend([f"--mode={mode}", "-o", str(out)])
    if no_x86_opt:
        cmd.append("--no-x86-opt")
    if mode == "str":
        if not re.search(r"(?m)^\s*(?:raw\s+)?(?:rec\s+)?solve\b", src_path.read_text(encoding="utf-8")):
            raise RuntimeError(
                f"{name}: {src_path.name} is an IO/BufIO benchmark without a `solve` entry; use --mode=io"
            )
        cmd.extend(["--entry=solve"])
        if str_arg is not None:
            cmd.append(f"--arg={str_arg}")
    cmd.append(str(src_path))
    env = dict(os.environ, DISP_ROOT=str(ROOT))
    t0 = time.monotonic()
    p = subprocess.run(cmd, cwd=ROOT, env=env, capture_output=True, text=True, timeout=timeout_s)
    elapsed_ms = (time.monotonic() - t0) * 1000.0
    if p.returncode != 0:
        raise RuntimeError(f"build failed for {name} (rc={p.returncode}): {p.stderr.strip() or p.stdout.strip()}")
    m = re.search(r"(\d+)\s+@x86 views", p.stdout)
    nviews = int(m.group(1)) if m else 0
    want_views = (mode == "io") if require_views is None else require_views
    if want_views and nviews < 1:
        raise RuntimeError(f"{name}: --mode=io built with 0 @x86 views ({p.stdout.strip()})")
    return elapsed_ms, out.stat().st_size, nviews


def verify_output(exe: Path, arg: str | None, stdin_bytes: bytes, expected_sha: str | None,
                  timeout_s: int, env: dict | None = None, extra_prefix: list[str] | None = None) -> tuple[bytes, float]:
    cmd = list(extra_prefix or []) + [str(exe)]
    if arg:
        cmd.extend(shlex.split(arg))
    t0 = time.monotonic()
    p = subprocess.run(cmd, input=stdin_bytes, capture_output=True, timeout=timeout_s, env=env)
    elapsed_s = time.monotonic() - t0
    if p.returncode != 0:
        raise RuntimeError(f"run failed for {exe.name} (rc={p.returncode}): {p.stderr[:200]!r}")
    got = sha256_bytes(p.stdout)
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


def fetch_and_build_official_c(c_src_dir: Path, c_bin_dir: Path) -> tuple[str, list[str]]:
    """Fetch SHA-256-verified official CLBG gcc sources and compile them with -O3 -march=native."""
    c_src_dir.mkdir(parents=True, exist_ok=True)
    c_bin_dir.mkdir(parents=True, exist_ok=True)
    cc = find_cc()
    if cc is None:
        raise RuntimeError("C compiler (gcc) is required for --status-artifact")
    env = dict(os.environ)
    env["NIX_ENFORCE_NO_NATIVE"] = "0"

    # helloworld C baseline
    hw_src = c_src_dir / "helloworld.c"
    hw_src.write_text('#include <stdio.h>\nint main(void){ puts("Hello world!"); return 0; }\n')
    subprocess.run([cc, "-O3", "-march=native", str(hw_src), "-o", str(c_bin_dir / "helloworld")], check=True, env=env)

    # Fetch pinned Debian Salsa CLBG gcc programs
    repo = c_src_dir / "upstream"
    pages = {case["gcc"]["entry"]: case["gcc"]["sha256"] for case in GAMES.values()}
    if not (repo / "ready").exists():
        if not (repo / ".git").exists():
            subprocess.run(["git", "init", "-q", str(repo)], check=True)
            subprocess.run(["git", "-C", str(repo), "remote", "add", "origin", CLBG_UPSTREAM], check=True)
        subprocess.run(["git", "-C", str(repo), "fetch", "-q", "--depth=1", "--filter=blob:none", "origin", CLBG_REV], check=True)
        subprocess.run(["git", "-C", str(repo), "checkout", CLBG_REV, "--", *(f"public/program/{p}.html" for p in pages)], check=True)
        (repo / "ready").touch()
    for page, expected in pages.items():
        c_file = c_src_dir / f"{page}.c"
        if c_file.exists() and sha256_bytes(c_file.read_bytes()) == expected:
            continue
        doc = (repo / "public/program" / f"{page}.html").read_text()
        pre = re.search(r"<pre[^>]*>(.*?)</pre>", doc, re.DOTALL)[1]
        text = html.unescape(re.sub(r"<[^>]+>", "", pre)).strip().replace("\xa0", " ")
        data = (text + "\n").encode()
        if sha256_bytes(data) != expected:
            raise ValueError(f"SHA-256 mismatch for official CLBG source {page}")
        c_file.write_bytes(data)

    khash = c_src_dir / "khash.h"
    if not (khash.exists() and sha256_bytes(khash.read_bytes()) == KHASH_SHA):
        data = urllib.request.urlopen(KHASH_URL, timeout=60).read()
        if sha256_bytes(data) != KHASH_SHA:
            raise ValueError("SHA-256 mismatch for khash.h")
        khash.write_bytes(data)

    apr_inc = shlex.split(subprocess.check_output(["apr-1-config", "--includes"], text=True))
    apr_ld = shlex.split(subprocess.check_output(["apr-1-config", "--link-ld"], text=True))
    gmp_flags = shlex.split(subprocess.check_output(["pkg-config", "--cflags", "--libs", "gmp"], text=True))
    pcre_flags = shlex.split(subprocess.check_output(["pkg-config", "--cflags", "--libs", "libpcre2-8"], text=True))

    base_flags = ["-O3", "-march=native", "-fomit-frame-pointer", "-std=gnu17", "-pthread"]
    for name, case in GAMES.items():
        cmd = [cc, *base_flags, "-I."]
        if name in CLBG_OPENMP:
            cmd.append("-fopenmp")
        if name == "mandelbrot":
            cmd.append("-ffp-contract=off")
        if name == "binarytrees":
            cmd.extend(apr_inc)
        cmd.extend([case["gcc"]["entry"] + ".c", "-o", str(c_bin_dir / name)])
        if name == "binarytrees":
            cmd.extend(apr_ld)
        elif name == "pidigits":
            cmd.extend(gmp_flags)
        elif name == "regexredux":
            cmd.extend(pcre_flags)
        else:
            cmd.append("-lm")
        subprocess.run(cmd, check=True, cwd=c_src_dir, env=env)

    cc_ver = subprocess.check_output([cc, "--version"], text=True).splitlines()[0]
    m = re.search(r"(\d+\.\d+\.\d+)", cc_ver)
    cc_label = f"GCC {m.group(1)}" if m else cc_ver
    return cc_label, ["-O3", "-march=native", "-fomit-frame-pointer", "-std=gnu17", "-fopenmp", "-ffp-contract=off", "-lm"]


def parse_paired_samples(output: str, reps: int) -> tuple[list[list[int]], list[list[int]]]:
    rows = output.strip().splitlines()
    if len(rows) != reps * 2:
        raise ValueError(f"Expected {reps * 2} sample lines, got {len(rows)}")
    samples: list[list[int]] = []
    c_samples: list[list[int]] = []
    for i, row in enumerate(rows):
        ns, rss, cpu = (int(tok) for tok in row.split())
        if ns <= 0 or rss < 0 or cpu < 0:
            raise ValueError(f"Invalid timer row: {row!r}")
        entry = [max(1, round(ns / 1000)), rss, cpu]
        if i % 4 in (1, 2):
            c_samples.append(entry)
        else:
            samples.append(entry)
    return samples, c_samples


def cpu_model_name() -> str:
    try:
        for line in Path("/proc/cpuinfo").read_text().splitlines():
            if line.startswith("model name"):
                return line.split(":", 1)[1].strip()
    except OSError:
        pass
    return platform.processor() or "unknown"


def run_status_artifact(compiler: Path, artifact_path: Path, clbg_reps: int, hw_reps: int,
                        warmups: int, timeout_s: int, c_cache: Path | None) -> int:
    if clbg_reps < 30:
        raise ValueError("--status-reps must be >= 30 for native-measurements.ts validation")
    print(f"Building status benchmark suite ({len(STATUS_WORKLOADS)} workloads, {clbg_reps} CLBG pairs, {hw_reps} startup pairs)...", flush=True)
    with tempfile.TemporaryDirectory(prefix="disp-status-clbg-") as td:
        tmp = Path(td)
        helper = compile_measure_helper(tmp)
        if helper is None:
            raise RuntimeError("Failed to compile scripts/measure-elf.c")
        d_bin = tmp / "disp"
        d_bin.mkdir()
        c_dir = c_cache.resolve() if c_cache else (tmp / "c_build")
        c_src = c_dir / "src"
        c_bin = c_dir / "bin"

        # 1. Build all 11 Disp binaries in parallel (checked IO for helloworld, --raw --mode=io for CLBG)
        def build_one(w: dict) -> tuple[str, float, int, int]:
            src = ROOT / w["sourceFile"]
            out = d_bin / w["key"]
            is_clbg = w["isClbg"]
            bms, esz, nv = build_task(
                compiler, w["key"], out, "io", False, None, timeout_s,
                src=src, raw=is_clbg, require_views=is_clbg,
            )
            return w["key"], bms, esz, nv

        t_build = time.monotonic()
        with concurrent.futures.ThreadPoolExecutor(max_workers=4) as ex:
            for key, bms, esz, nv in ex.map(build_one, STATUS_WORKLOADS):
                print(f"  built Disp {key:14} {esz/1024:7.1f} KB  views={nv}  ({bms/1000:.1f}s)", flush=True)
        print(f"All {len(STATUS_WORKLOADS)} Disp binaries built in {time.monotonic() - t_build:.1f}s.", flush=True)

        # 2. Fetch & compile official CLBG gcc binaries + helloworld.c
        cc_label, cc_flags = fetch_and_build_official_c(c_src, c_bin)
        print(f"All {len(STATUS_WORKLOADS)} official C baselines built with {cc_label}.", flush=True)

        env4 = dict(
            os.environ,
            OMP_NUM_THREADS=str(CLBG_C_THREADS),
            OMP_THREAD_LIMIT=str(CLBG_C_THREADS),
            OMP_DYNAMIC="FALSE",
            OMP_WAIT_POLICY="PASSIVE",
        )
        taskset_prefix = ["taskset", "-c", "0-3"] if shutil.which("taskset") else []

        # Prepare FASTA stdin files (small + workload sizes) using verified C fasta
        needed_fastas = {GAMES["fasta"]["small"]} | {w["stdinN"] for w in STATUS_WORKLOADS if w["stdinN"] is not None}
        fasta_bytes: dict[int, bytes] = {}
        fasta_paths: dict[int, Path] = {}
        for fn in sorted(needed_fastas):
            exp = GAMES["fasta"]["stdout"]["small"] if fn == GAMES["fasta"]["small"] else None
            out_b, _ = verify_output(c_bin / "fasta", str(fn), b"", exp, timeout_s, env=env4, extra_prefix=taskset_prefix)
            fasta_bytes[fn] = out_b
            fp = tmp / f"fasta_{fn}.txt"
            fp.write_bytes(out_b)
            fasta_paths[fn] = fp

        # 3. Verify exact small SHA-256 + workload SHA-256 parity and run alternating paired timing
        records = []
        hdr = f"{'task':14} {'N':>8} {'disp_ms':>9} {'c4_ms':>8} {'ratio':>8} {'d_MB':>6} {'c_MB':>6} {'gz_B':>6}  c_entry"
        print(hdr, flush=True)
        for w in STATUS_WORKLOADS:
            key = w["key"]
            d_exe = d_bin / key
            c_exe = c_bin / key
            d_arg = w["cliArg"]
            c_arg = f"-t {CLBG_C_THREADS} {d_arg}" if key == "fannkuchredux" else d_arg
            c_entry = GAMES[key]["gcc"]["entry"] if w["isClbg"] else "helloworld-c"

            # Verify games.json small SHA-256 first for every CLBG task
            if w["isClbg"]:
                g = GAMES[key]
                sm_arg = str(g["small"]) if g["small"] is not None else ""
                sm_c_arg = f"-t {CLBG_C_THREADS} {sm_arg}" if key == "fannkuchredux" else sm_arg
                sm_in = fasta_bytes[g["stdin"]["small"]] if "stdin" in g else b""
                sm_sha = g["stdout"]["small"]
                verify_output(d_exe, sm_arg, sm_in, sm_sha, timeout_s, env=env4, extra_prefix=taskset_prefix)
                verify_output(c_exe, sm_c_arg, sm_in, sm_sha, timeout_s, env=env4, extra_prefix=taskset_prefix)

            # Verify exact byte-for-byte stdout equality on the timed workload
            stdin_n = w["stdinN"]
            in_bytes = fasta_bytes[stdin_n] if stdin_n is not None else b""
            in_path = str(fasta_paths[stdin_n]) if stdin_n is not None else ""
            c_out, _ = verify_output(c_exe, c_arg, in_bytes, None, timeout_s, env=env4, extra_prefix=taskset_prefix)
            out_sha = sha256_bytes(c_out)
            d_out, _ = verify_output(d_exe, d_arg, in_bytes, out_sha, timeout_s, env=env4, extra_prefix=taskset_prefix)
            assert d_out == c_out

            reps = hw_reps if key == "helloworld" else clbg_reps
            cmd = taskset_prefix + [str(helper), str(reps), str(warmups), in_path, d_arg, str(d_exe), str(c_exe)]
            if c_arg != d_arg:
                cmd.append(c_arg)
            p = subprocess.run(cmd, env=env4, capture_output=True, text=True, check=True, timeout=timeout_s * (reps + warmups))
            samples, c_samples = parse_paired_samples(p.stdout, reps)

            src_path = ROOT / w["sourceFile"]
            src_bytes = src_path.read_bytes()
            d_bytes = d_exe.read_bytes()
            c_bytes = c_exe.read_bytes()
            sample_out = (
                c_out.decode("utf-8", errors="replace").strip()
                if len(c_out) < 64
                else f"{len(c_out)} B · {out_sha[:12]}"
            )
            rec = {
                "key": key,
                "name": w["name"],
                "category": w["category"],
                "isClbg": w["isClbg"],
                "workers": 1,
                "cWorkers": w["cWorkers"],
                "cEntry": c_entry,
                "sourceFile": w["sourceFile"],
                "params": w["params"],
                "cliArg": d_arg,
                "sourceSha256": sha256_bytes(src_bytes),
                "binarySha256": sha256_bytes(d_bytes),
                "cBinarySha256": sha256_bytes(c_bytes),
                **({"stdinSha256": sha256_bytes(in_bytes)} if stdin_n is not None else {}),
                "stdoutSha256": out_sha,
                "dispGzBytes": gzip_bytes(src_path),
                "elfBytes": len(d_bytes),
                "sampleOutput": sample_out,
                "samples": samples,
                "cSamples": c_samples,
            }
            records.append(rec)

            d_med = statistics.median(s[0] / 1000.0 for s in samples)
            c_med = statistics.median(s[0] / 1000.0 for s in c_samples)
            d_rss = max(s[1] for s in samples) / 1024.0
            c_rss = max(s[1] for s in c_samples) / 1024.0
            n_lbl = d_arg or (str(stdin_n) if stdin_n else "-")
            print(
                f"{key:14} {n_lbl:>8} {d_med:9.2f} {c_med:8.2f} {d_med/c_med:7.1f}x {d_rss:6.1f} {c_rss:6.1f} {rec['dispGzBytes']:6d}  {c_entry}",
                flush=True,
            )

        rev = subprocess.check_output(["git", "rev-parse", "HEAD"], cwd=ROOT, text=True).strip()
        node_ver = subprocess.check_output(["node", "--version"], text=True).strip()
        harness_hash = sha256_bytes(
            Path(__file__).read_bytes() + MEASURE_SRC.read_bytes() + NATIVE_MEAS_TS.read_bytes()
        )
        rel = platform.release().split(".")
        sys_str = f"linux x64 {'.'.join(rel[:2])}"
        run_obj = {
            "version": 2,
            "recordedAt": datetime.datetime.now(datetime.timezone.utc).isoformat().replace("+00:00", "Z"),
            "revision": rev,
            "harnessSha256": harness_hash,
            "compilerSha256": sha256_bytes(compiler.read_bytes()),
            "machine": {
                "cpu": cpu_model_name(),
                "logicalCpus": os.cpu_count() or 1,
                "cThreads": CLBG_C_THREADS,
                "system": sys_str,
                "compiler": cc_label,
                "flags": cc_flags,
                "node": node_ver,
            },
            "warmups": warmups,
            "order": "alternating, Disp first",
            "units": "wall us, peak RSS KiB, CPU us",
            "records": records,
        }
        artifact_path.parent.mkdir(parents=True, exist_ok=True)
        artifact_path.write_text(json.dumps(run_obj, indent=2) + "\n")
        print(f"Wrote {artifact_path} ({len(records)} matched paired workloads).", flush=True)
    return 0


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
    parser.add_argument("--status-artifact", type=Path, help="run full paired status suite vs official 4-core CLBG gcc and write native.json")
    parser.add_argument("--status-reps", type=int, default=30, help="alternating pairs per CLBG task in --status-artifact mode (default: 30)")
    parser.add_argument("--status-hw-reps", type=int, default=100, help="alternating pairs for helloworld in --status-artifact mode (default: 100)")
    parser.add_argument("--status-warmups", type=int, default=2, help="warmup pairs in --status-artifact mode (default: 2)")
    parser.add_argument("--c-cache", type=Path, help="optional directory to cache fetched/built official CLBG C baselines")
    args = parser.parse_args()

    compiler = args.compiler.resolve()
    if args.status_artifact:
        return run_status_artifact(
            compiler, args.status_artifact.resolve(), args.status_reps,
            args.status_hw_reps, args.status_warmups, args.timeout, args.c_cache,
        )

    names = args.only or TASKS
    need_fasta = any("stdin" in GAMES[n] for n in names)

    with tempfile.TemporaryDirectory(prefix="clbg-") as td:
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
            got_sha = sha256_bytes(out_bytes)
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
    print(f"clbg: {len(rows)}/{len(names)} verified OK (mode={args.mode}, x86_opt={not args.no_x86_opt})")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
