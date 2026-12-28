#!/usr/bin/env python
"""Lightweight performance telemetry, canary runner, and Pareto report for Disp.

Subcommands:
  run     Run fixed canary workloads (quick, edits or full) and append JSONL telemetry.
  wrap    Wrap any command, stream output live, record verify/GC/JIT telemetry.
  report  Print a post-hoc Pareto breakdown, bottleneck flags, and slowest decls.
  diff    Compare two commits, labels, or compiler SHA prefixes in the perf log.

Default log path: `.disp-cache/perf-log.jsonl` (gitignored; override via `--log`
or `DISP_PERF_LOG`). Every `disp` run is memory/time-capped via `scripts/capped.sh`.
"""

from __future__ import annotations

import argparse
from collections import defaultdict
import datetime as dt
import fcntl
import hashlib
import json
import math
import os
from pathlib import Path
import platform
import re
import shutil
import struct
import subprocess
import sys
import tempfile
import threading
import time

ROOT = Path(__file__).resolve().parents[1]
DEFAULT_DISP = Path(os.environ.get("DISP_NATIVE") or ROOT / ".disp-cache/native/disp")
DEFAULT_LOG = Path(os.environ.get("DISP_PERF_LOG") or ROOT / ".disp-cache/perf-log.jsonl")
CAPPED = ROOT / "scripts/capped.sh"

# Warm workloads reuse verified imports when available. The first run includes filling the cache.
WORKLOADS: dict[str, dict] = {
    "loader_test": {
        "presets": ("quick", "full"),
        "kind": "disp",
        "args": ["test", "--profile", "lib/frontend/loader.test.disp"],
        "mod_cache": True,
        "timeout_s": 120,
        "desc": "Frontend and loader tests",
    },
    "word_laws_warm": {
        "presets": ("quick", "full"),
        "kind": "disp",
        "args": ["test", "--verify", "--profile", "lib/wire/word_laws.test.disp"],
        "mod_cache": True,
        "timeout_s": 180,
        "desc": "Warm disk-cached verification of lib/wire/word_laws.test.disp",
    },
    "synth_cert_warm": {
        "presets": ("quick", "full"),
        "kind": "disp",
        "args": ["test", "--verify", "--profile", "lib/wire/synth_cert.test.disp"],
        "mod_cache": True,
        "timeout_s": 240,
        "desc": "Warm disk-cached verification of lib/wire/synth_cert.test.disp",
    },
    "bit_cert_warm": {
        "presets": ("quick", "full"),
        "kind": "disp",
        "args": ["test", "--verify", "--profile", "lib/wire/bit_cert.test.disp"],
        "mod_cache": True,
        "timeout_s": 900,
        "desc": "Warm disk-cached verification of lib/wire/bit_cert.test.disp",
    },
    "warm_single_proof": {
        "presets": ("quick", "full"),
        "kind": "proof_warm",
        "policy": "full|auto|default",
        "mod_cache": True,
        "timeout_s": 600,
        "desc": "Throughput on six proofs with preloaded imports",
    },
    "warm_file_edit": {
        "presets": ("edits", "full"),
        "kind": "proof_edit",
        "mod_cache": True,
        "timeout_s": 420,
        "desc": "Median latency restoring the final declaration or block in three real modules",
    },
    "word_laws_cold": {
        "presets": ("full",),
        "kind": "disp",
        "args": ["test", "--verify", "--profile", "lib/wire/word_laws.test.disp"],
        "mod_cache": False,
        "timeout_s": 240,
        "desc": "Cold verification (DISP_MOD_CACHE=0) of lib/wire/word_laws.test.disp",
    },
    "synth_cert_cold": {
        "presets": ("full",),
        "kind": "disp",
        "args": ["test", "--verify", "--profile", "lib/wire/synth_cert.test.disp"],
        "mod_cache": False,
        "timeout_s": 300,
        "desc": "Cold verification (DISP_MOD_CACHE=0) of lib/wire/synth_cert.test.disp",
    },
    "self_build": {
        "presets": ("full",),
        "kind": "self_build",
        "mod_cache": False,
        "timeout_s": 600,
        "desc": "Single-stage compiler self-build into a temp ELF64 binary",
    },
}


def sha256_file(path: Path) -> str | None:
    if not path.is_file():
        return None
    h = hashlib.sha256()
    with path.open("rb") as f:
        for chunk in iter(lambda: f.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def git_info() -> dict:
    info = {"commit": "unknown", "dirty": False, "branch": "unknown"}
    try:
        info["commit"] = subprocess.check_output(
            ["git", "rev-parse", "--short=12", "HEAD"], cwd=ROOT, text=True, stderr=subprocess.DEVNULL
        ).strip()
        info["branch"] = subprocess.check_output(
            ["git", "rev-parse", "--abbrev-ref", "HEAD"], cwd=ROOT, text=True, stderr=subprocess.DEVNULL
        ).strip()
        st = subprocess.check_output(
            ["git", "status", "--porcelain"], cwd=ROOT, text=True, stderr=subprocess.DEVNULL
        )
        info["dirty"] = bool(st.strip())
    except OSError:
        pass
    except subprocess.CalledProcessError:
        pass
    return info


def compiler_key() -> str | None:
    script = ROOT / "scripts/compiler-key.sh"
    if not script.is_file():
        return None
    try:
        return subprocess.check_output([str(script)], cwd=ROOT, text=True, stderr=subprocess.DEVNULL).strip()
    except (OSError, subprocess.CalledProcessError):
        return None


def load_view_names(disp_path: Path | None = None) -> list[str]:
    """Read CLI_SELF_JIT_TARGETS + CompilerWork.symbolic when disp_path matches current checkout."""
    if disp_path is not None:
        src_file = Path(f"{disp_path}.sources")
        ck = compiler_key()
        try:
            if not src_file.is_file() or not ck or src_file.read_text().strip() != ck:
                return []
        except OSError:
            return []
    names: list[str] = []
    cli = ROOT / "lib/frontend/cli.disp"
    gen = ROOT / "lib/legacy_compiler/flywheel/generation.disp"
    try:
        if cli.is_file():
            m = re.search(r"raw\s+CLI_SELF_JIT_TARGETS\s*:=\s*\[(.*?)\]", cli.read_text(), re.S)
            if m:
                names.extend(re.findall(r'"([^"]+)"', m.group(1)))
        if gen.is_file():
            m = re.search(r"symbolic\s*:=\s*\[(.*?)\]", gen.read_text(), re.S)
            if m:
                names.extend(re.findall(r'"([^"]+)"', m.group(1)))
    except OSError:
        pass
    return names


def rel_path(p: str) -> str:
    try:
        return str(Path(p).resolve().relative_to(ROOT.resolve()))
    except (OSError, ValueError):
        return p


def parse_stderr_telemetry(lines: list[str]) -> dict:
    """Parse per-declaration work and reuse emitted by `disp --profile`."""
    search_ns = 0
    check_ns = 0
    extra_ns = 0
    edges_ns = 0
    tests_ns = 0
    decls = 0
    extra_dep_decls = 0
    tests_count = 0
    stage_counts: dict[str, int] = defaultdict(int)
    by_mod: dict[str, dict[str, float | int]] = {}
    decl_rows: list[tuple[float, dict]] = []
    errors: list[str] = []
    reuse: dict[str, int] = {}

    for raw in lines:
        ln = raw.rstrip("\r\n")
        if ln.startswith("verify_ns "):
            parts = ln[10:].rsplit(" ", 8)
            if len(parts) != 9:
                continue
            vp, decl, t0_s, ts_s, ti_s, td_s, nd_s, ex_s, st = parts
            try:
                t0, ts, ti, td = int(t0_s), int(ts_s), int(ti_s), int(td_s)
                nd, ex = int(nd_s), int(ex_s)
            except ValueError:
                continue
            s_ns = max(0, ts - t0)
            c_ns = max(0, ti - ts)
            e_ns = max(0, td - ti)
            tot_ns = max(0, td - t0)
            search_ns += s_ns
            check_ns += c_ns
            extra_ns += e_ns
            decls += 1
            if ex:
                extra_dep_decls += 1
            stage_counts[st] += 1
            mod = rel_path(vp)
            mrec = by_mod.setdefault(
                mod, {"decls": 0, "search_ms": 0.0, "check_ms": 0.0, "extra_ms": 0.0, "edges_ms": 0.0}
            )
            mrec["decls"] = int(mrec["decls"]) + 1
            mrec["search_ms"] = round(float(mrec["search_ms"]) + s_ns / 1e6, 2)
            mrec["check_ms"] = round(float(mrec["check_ms"]) + c_ns / 1e6, 2)
            mrec["extra_ms"] = round(float(mrec["extra_ms"]) + e_ns / 1e6, 2)
            decl_rows.append((
                tot_ns / 1e6,
                {
                    "module": mod,
                    "decl": decl,
                    "total_ms": round(tot_ns / 1e6, 2),
                    "search_ms": round(s_ns / 1e6, 2),
                    "check_ms": round(c_ns / 1e6, 2),
                    "extra_ms": round(e_ns / 1e6, 2),
                    "deps": nd,
                    "used_extra": ex,
                    "stage": st,
                },
            ))
        elif ln.startswith("verify_reuse "):
            parts = ln[13:].rsplit(" ", 4)
            if len(parts) != 5 or not all(x.isdecimal() for x in parts[1:]):
                errors.append(ln)
                continue
            for key, value in zip(("total", "reused", "checked", "prefix"), parts[1:]):
                reuse[key] = reuse.get(key, 0) + int(value)
        elif ln.startswith("verify_edges_ns "):
            parts = ln[16:].rsplit(" ", 3)
            if len(parts) != 4:
                continue
            vp, te0_s, te1_s, _n_s = parts
            try:
                dt_ns = max(0, int(te1_s) - int(te0_s))
            except ValueError:
                continue
            edges_ns += dt_ns
            mod = rel_path(vp)
            mrec = by_mod.setdefault(
                mod, {"decls": 0, "search_ms": 0.0, "check_ms": 0.0, "extra_ms": 0.0, "edges_ms": 0.0}
            )
            mrec["edges_ms"] = round(float(mrec["edges_ms"]) + dt_ns / 1e6, 2)
        elif ln.startswith("test_ns "):
            parts = ln[8:].rsplit(" ", 3)
            if len(parts) != 4:
                continue
            _vp, _idx, t0_s, t1_s = parts
            try:
                tests_ns += max(0, int(t1_s) - int(t0_s))
                tests_count += 1
            except ValueError:
                continue
        elif ln.strip():
            errors.append(ln)

    decl_rows.sort(key=lambda pair: pair[0], reverse=True)
    return {
        "decls": decls,
        "extra_dep_decls": extra_dep_decls,
        "search_s": round(search_ns / 1e9, 4),
        "check_s": round(check_ns / 1e9, 4),
        "extra_s": round(extra_ns / 1e9, 4),
        "edges_s": round(edges_ns / 1e9, 4),
        "tests_s": round(tests_ns / 1e9, 4),
        "tests_count": tests_count,
        "stage_counts": dict(stage_counts),
        **({"reuse": reuse} if reuse else {}),
        "top_decls": [row for _, row in decl_rows[:10]],
        "by_module": by_mod,
        "stderr_tail": errors[-5:],
    }


def parse_elf_profile(path: Path, view_names: list[str]) -> dict | None:
    """Decode `DISP_ELF_PROFILE=1` fd-3 binary snapshot (32B header + N*32B views)."""
    if not path.is_file():
        return None
    data = path.read_bytes()
    if len(data) < 32:
        return None
    sweeps, gc_copies, peak_live, view_hits = struct.unpack("<4Q", data[:32])
    trailing_bytes = (len(data) - 32) % 32
    n_views = (len(data) - 32) // 32
    views = []
    tot_calls = tot_cycles = tot_allocs = tot_traps = 0
    trapping = []
    for i in range(n_views):
        calls, cycles, allocs, traps = struct.unpack("<4Q", data[32 + i * 32 : 64 + i * 32])
        tot_calls += calls
        tot_cycles += cycles
        tot_allocs += allocs
        tot_traps += traps
        name = view_names[i] if i < len(view_names) else f"view#{i}"
        rec = {"idx": i, "name": name, "calls": calls, "cycles": cycles, "allocs": allocs, "traps": traps}
        if calls > 0 or traps > 0:
            views.append(rec)
        if traps > 0:
            trapping.append(rec)
    views.sort(key=lambda r: r["cycles"], reverse=True)
    return {
        "gc_sweeps": sweeps,
        "gc_copies": gc_copies,
        "peak_live_nodes": peak_live,
        "view_hits": view_hits,
        "jit_views": n_views,
        "jit_calls": tot_calls,
        "jit_cycles": tot_cycles,
        "jit_allocs": tot_allocs,
        "trailing_bytes": trailing_bytes,
        "jit_traps": tot_traps,
        "top_views": views[:8],
        "trapping_views": trapping,
    }


def run_measured(
    cmd: list[str],
    *,
    env: dict[str, str],
    mem_max: str,
    swap_max: str,
    timeout_s: int,
    elf_profile: bool,
    stream: bool,
    view_names: list[str],
) -> tuple[int, list[str], list[str], dict]:
    """Run a command under `scripts/capped.sh`, capturing wall, RSS, stderr telemetry, and ELF counters."""
    run_env = dict(env)
    run_env.setdefault("DISP_ROOT", str(ROOT))
    run_env["DISP_MEM_MAX"] = mem_max
    run_env["DISP_SWAP_MAX"] = swap_max
    run_env["DISP_TIMEOUT"] = "0"
    cmd = ["timeout", "--kill-after=5s", str(timeout_s), *cmd]

    with tempfile.TemporaryDirectory(prefix="disp-perf-") as td:
        prof_path = Path(td) / "elf_profile.bin"
        if elf_profile:
            run_env["DISP_ELF_PROFILE"] = "1"
            wrapped = [str(CAPPED), "bash", "-c", 'exec 3>"$1"; shift; exec "$@"', "_", str(prof_path), *cmd]
        else:
            wrapped = [str(CAPPED), *cmd]

        out_lines: list[str] = []
        err_lines: list[str] = []
        t0 = time.monotonic()
        proc = subprocess.Popen(
            wrapped, cwd=ROOT, env=run_env, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True
        )

        def drain(pipe, sink, dest):
            assert pipe is not None
            for line in pipe:
                sink.append(line)
                if dest is not None:
                    dest.write(line)
                    dest.flush()

        t_out = threading.Thread(target=drain, args=(proc.stdout, out_lines, sys.stdout if stream else None))
        t_err = threading.Thread(target=drain, args=(proc.stderr, err_lines, sys.stderr if stream else None))
        t_out.start()
        t_err.start()
        _, status, usage = os.wait4(proc.pid, 0)
        proc.returncode = os.waitstatus_to_exitcode(status)
        t_out.join()
        t_err.join()
        proc.stdout.close()
        proc.stderr.close()
        wall_s = time.monotonic() - t0

        telem = parse_stderr_telemetry(err_lines)
        elf = parse_elf_profile(prof_path, view_names) if elf_profile else None
        accounted = (
            telem["search_s"] + telem["check_s"] + telem["extra_s"] + telem["edges_s"] + telem["tests_s"]
        )
        metrics = {
            "rc": proc.returncode,
            "ok": proc.returncode == 0,
            "wall_s": round(wall_s, 3),
            "user_s": round(usage.ru_utime, 3),
            "sys_s": round(usage.ru_stime, 3),
            "peak_rss_mb": round(usage.ru_maxrss / 1024.0, 1),
            "other_s": round(max(0.0, wall_s - accounted), 4),
            "verify": telem,
            "runtime": elf,
        }
        return proc.returncode, out_lines, err_lines, metrics


def make_base_record(
    disp: Path,
    label: str | None,
    preset: str | None,
    *,
    run_id: str | None = None,
    generation: int | None = None,
) -> dict:
    g = git_info()
    try:
        load1 = round(os.getloadavg()[0], 2)
    except OSError:
        load1 = None
    env_gen = os.environ.get("DISP_GENERATION", "")
    gen_val = generation if generation is not None else (int(env_gen) if env_gen.isdigit() else None)
    return {
        "schema": 1,
        "ts": dt.datetime.now(dt.timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ"),
        "arch": platform.machine(),
        "host_role": os.environ.get("DISP_HOST_ROLE", ""),
        "run_id": run_id if run_id is not None else os.environ.get("DISP_RUN_ID", ""),
        "generation": gen_val,
        "proof_policy": os.environ.get("DISP_PROOF_POLICY", ""),
        "commit": g["commit"],
        "dirty": g["dirty"],
        "branch": g["branch"],
        "compiler": rel_path(str(disp)),
        "compiler_sha256": sha256_file(disp),
        "compiler_bytes": disp.stat().st_size if disp.is_file() else None,
        "compiler_key": compiler_key(),
        "host_load1": load1,
        "label": label or "",
        "preset": preset or "",
    }


def append_log(log_path: Path, records: list[dict]) -> None:
    log_path.parent.mkdir(parents=True, exist_ok=True)
    with log_path.open("a", encoding="utf-8") as f:
        fcntl.flock(f.fileno(), fcntl.LOCK_EX)
        try:
            for rec in records:
                f.write(json.dumps(rec, sort_keys=False) + "\n")
            f.flush()
        finally:
            fcntl.flock(f.fileno(), fcntl.LOCK_UN)


def load_log(paths: list[Path]) -> list[dict]:
    records: list[dict] = []
    for p in paths:
        if not p.is_file():
            continue
        with p.open("r", encoding="utf-8") as f:
            for line in f:
                s = line.strip()
                if not s:
                    continue
                try:
                    records.append(json.loads(s))
                except json.JSONDecodeError:
                    continue
    return records


def format_one_line(rec: dict) -> str:
    v = rec.get("verify") or {}
    rt = rec.get("runtime") or {}
    status = "OK" if rec.get("ok") else f"FAIL({rec.get('rc')})"
    bits = [
        f"{rec['workload']:<20s}",
        f"{status:<8s}",
        f"wall={rec['wall_s']:6.2f}s",
        f"s={v.get('search_s', 0.0):5.2f}s",
        f"c={v.get('check_s', 0.0):5.2f}s",
        f"other={rec.get('other_s', 0.0):5.2f}s",
        f"rss={rec.get('peak_rss_mb', 0.0):6.1f}MB",
    ]
    if rt:
        bits.append(f"gc={rt.get('gc_sweeps', 0)}/{rt.get('gc_copies', 0)}")
        bits.append(f"traps={rt.get('jit_traps', 0)}")
    pw = rec.get("proof_warm")
    if pw:
        bits.append(f"exp/hr={pw.get('verified_experiments_per_hour')} (fresh={pw.get('fresh_disk_cache_exp_per_hour')})")
    if "proof_edit" in rec:
        bits.append(f"median_edit={rec['proof_edit']['median_s']:.4f}s")
    if rec.get("host_load1") is not None:
        bits.append(f"load={rec['host_load1']:.2f}")
    return " ".join(bits)


def proof_summary(kind: str, data: dict) -> dict:
    """Condense a successful benchmark. A partial run cannot provide a comparison point."""
    if not isinstance(data, dict) or data.get("ok") is not True:
        raise ValueError("proof workload failed or returned no result")
    metric = "median_s" if kind == "proof_edit" else "mean_single_proof_s"
    if not math.isfinite(data[metric]) or data[metric] <= 0:
        raise ValueError("invalid proof latency")
    if kind == "proof_warm":
        return {
            "policy": data["policy"],
            "preload_wall_s": data["preload_wall_s"],
            metric: data[metric],
            "verified_experiments_per_hour": data["verified_experiments_per_hour"],
            "fresh_disk_cache_mean_s": data.get("fresh_disk_cache_mean_s"),
            "fresh_disk_cache_exp_per_hour": data.get("fresh_disk_cache_exp_per_hour"),
        }
    modules = {}
    if not isinstance(data["modules"], dict) or not data["modules"]:
        raise ValueError("missing edit modules")
    for name, row in data["modules"].items():
        if not row["edits"] or not math.isfinite(row["median_s"]) or row["median_s"] <= 0:
            raise ValueError("invalid edit samples")
        for sample in row["edits"]:
            if not math.isfinite(sample["wall_s"]) or sample["wall_s"] <= 0 or sample["target_decls"] < 1:
                raise ValueError("expected a timed, verified edit")
        modules[name] = {
            "median_s": row["median_s"],
            "unchanged_s": row["unchanged"]["wall_s"],
            "preload_s": row["initial"]["wall_s"],
            "samples_s": [e["wall_s"] for e in row["edits"]],
            "checked": [e["target_decls"] for e in row["edits"]],
            "reuse": [e["reuse"] for e in row["edits"]],
        }
    return {"median_s": data[metric], "policy": data["policy"], "modules": modules}


def run_workload(
    name: str,
    spec: dict,
    *,
    disp: Path,
    label: str | None,
    preset: str | None,
    mem_max: str,
    swap_max: str,
    timeout_override: int | None,
    cache_dir: Path | None,
    view_names: list[str],
    run_id: str | None = None,
    generation: int | None = None,
) -> dict:
    rec = make_base_record(disp, label, preset, run_id=run_id, generation=generation)
    rec["workload"] = name
    rec["mod_cache"] = bool(spec.get("mod_cache", True))
    timeout_s = timeout_override if timeout_override is not None else int(spec.get("timeout_s", 300))

    env = dict(os.environ, DISP_ROOT=str(ROOT), DISP_MOD_CACHE="1" if rec["mod_cache"] else "0")
    if cache_dir is not None:
        env["DISP_MOD_CACHE_DIR"] = str(cache_dir)

    kind = spec["kind"]
    if kind == "disp":
        cmd = [str(disp), *spec["args"]]
        _rc, out, _err, metrics = run_measured(
            cmd, env=env, mem_max=mem_max, swap_max=swap_max, timeout_s=timeout_s,
            elf_profile=True, stream=False, view_names=view_names,
        )
        rec.update(metrics)
        rec["stdout_tail"] = out[-1].strip() if out else ""
    elif kind == "self_build":
        with tempfile.TemporaryDirectory(prefix="disp-perf-sb-") as td:
            out_bin = Path(td) / "disp-sb"
            cmd = [str(disp), "self-build", "-o", str(out_bin)]
            _rc, out, _err, metrics = run_measured(
                cmd, env=env, mem_max=mem_max, swap_max=swap_max, timeout_s=timeout_s,
                elf_profile=True, stream=False, view_names=view_names,
            )
            rec.update(metrics)
            rec["output_bytes"] = out_bin.stat().st_size if out_bin.is_file() else None
            rec["stdout_tail"] = out[-1].strip() if out else ""
    elif kind in ("proof_warm", "proof_edit"):
        cmd = [
            sys.executable, str(ROOT / "scripts/proof_bench.py"),
            "--disp", str(disp),
            "--mode", "warm" if kind == "proof_warm" else "edit",
            "--policy", spec.get("policy", ""),
            "--timeout-s", str(timeout_s),
        ]
        if cache_dir is not None:
            cmd.extend(["--cache-dir", str(cache_dir)])
        if not rec["mod_cache"]:
            cmd.append("--cold-imports")
        _rc, out, _err, metrics = run_measured(
            cmd, env=env, mem_max=mem_max, swap_max=swap_max, timeout_s=timeout_s + 60,
            elf_profile=False, stream=False, view_names=view_names,
        )
        rec.update(metrics)
        if rec["ok"]:
            try:
                rec[kind] = proof_summary(kind, json.loads("".join(out)))
            except (ValueError, KeyError, TypeError) as exc:
                rec.update(ok=False, error=f"invalid benchmark result: {exc}")
    else:
        raise ValueError(f"unknown workload kind: {kind}")
    return rec


def cmd_run(args: argparse.Namespace) -> int:
    if args.list:
        for name, spec in WORKLOADS.items():
            presets = ",".join(spec["presets"])
            print(f"{name:<20s} [{presets:<10s}] {spec['desc']}")
        return 0

    disp = args.disp.resolve()
    if not disp.is_file():
        print(f"perf: compiler not found: {disp}", file=sys.stderr)
        return 2

    if args.only:
        names = [n.strip() for n in args.only.split(",") if n.strip()]
        unknown = [n for n in names if n not in WORKLOADS]
        if unknown:
            print(f"perf: unknown workload(s): {', '.join(unknown)}", file=sys.stderr)
            return 2
        preset_tag = "custom"
    else:
        names = [n for n, s in WORKLOADS.items() if args.preset in s["presets"]]
        preset_tag = args.preset

    view_names = load_view_names(disp)
    temp_cache_ctx = tempfile.TemporaryDirectory(prefix="disp-perf-cache-") if args.isolated_cache else None
    try:
        cache_dir = Path(temp_cache_ctx.name) if temp_cache_ctx is not None else args.cache_dir
        records: list[dict] = []
        any_fail = False
        for name in names:
            rec = run_workload(
                name, WORKLOADS[name],
                disp=disp, label=args.label, preset=preset_tag,
                mem_max=args.mem_max, swap_max=args.swap_max,
                timeout_override=args.timeout_s, cache_dir=cache_dir,
                view_names=view_names,
                run_id=args.run_id, generation=args.generation,
            )
            records.append(rec)
            if not args.no_log:
                append_log(args.log, [rec])
            if not rec["ok"]:
                any_fail = True
            if not args.json:
                print(format_one_line(rec), flush=True)
        if not args.no_log and not args.json:
            print(f"[perf] appended {len(records)} record(s) -> {rel_path(str(args.log))}", flush=True)
        if args.json:
            print(json.dumps(records, indent=2))
        return 1 if any_fail else 0
    finally:
        if temp_cache_ctx is not None:
            temp_cache_ctx.cleanup()


def looks_like_disp_elf(exe: str) -> bool:
    p = Path(exe)
    if not p.is_file():
        found = shutil.which(exe)
        if not found:
            return False
        p = Path(found)
    try:
        magic = p.read_bytes()[:4]
    except OSError:
        return False
    return magic == b"\x7fELF" and ("disp" in p.name or p.name.startswith("disp"))


def cmd_wrap(args: argparse.Namespace) -> int:
    cmd = list(args.cmd)
    if cmd and cmd[0] == "--":
        cmd = cmd[1:]
    if not cmd:
        print("perf wrap: missing command after `--`", file=sys.stderr)
        return 2

    exe_path = Path(cmd[0])
    if exe_path.is_file():
        disp_path = exe_path.resolve()
    else:
        resolved = shutil.which(cmd[0])
        disp_path = Path(resolved).resolve() if resolved else DEFAULT_DISP
    elf_prof = (
        True if args.elf_profile == "on"
        else False if args.elf_profile == "off"
        else looks_like_disp_elf(cmd[0])
    )
    name = args.name
    if not name:
        # Derive a stable short workload name from the command arguments.
        disp_files = [Path(a).name for a in cmd[1:] if a.endswith(".disp")]
        name = f"wrap:{disp_files[-1]}" if disp_files else f"wrap:{Path(cmd[0]).name}"

    view_names = load_view_names(disp_path) if elf_prof else []
    rc, _out, _err, metrics = run_measured(
        cmd, env=dict(os.environ),
        mem_max=args.mem_max, swap_max=args.swap_max, timeout_s=args.timeout_s,
        elf_profile=elf_prof, stream=True, view_names=view_names,
    )
    sens_keys = ("token", "secret", "password", "apikey", "api_key", "api-key")
    redacted_cmd: list[str] = []
    redact_next = False
    for a in cmd:
        if redact_next:
            redacted_cmd.append("<redacted>")
            redact_next = False
            continue
        low = a.lower()
        if any(k in low for k in sens_keys):
            if "=" in a:
                redacted_cmd.append(a.split("=", 1)[0] + "=<redacted>")
            elif a.startswith("-"):
                redacted_cmd.append(a)
                redact_next = True
            else:
                redacted_cmd.append("<redacted>")
        else:
            redacted_cmd.append(a)
    rec = make_base_record(disp_path, args.label, "wrap", run_id=args.run_id, generation=args.generation)
    rec["workload"] = name
    rec["cmd"] = redacted_cmd
    rec["mod_cache"] = os.environ.get("DISP_MOD_CACHE", "1") != "0"
    rec.update(metrics)
    if not args.no_log:
        append_log(args.log, [rec])
    print(f"[perf] {format_one_line(rec)}", file=sys.stderr)
    return rc


def detect_flags(rec: dict) -> list[str]:
    flags: list[str] = []
    v = rec.get("verify") or {}
    rt = rec.get("runtime") or {}
    if not rec.get("ok"):
        flags.append(f"FAILED(rc={rec.get('rc')})")
    if rt.get("jit_traps", 0) > 0:
        flags.append(f"JIT_TRAPS={rt['jit_traps']}")
    if rt.get("trailing_bytes", 0) > 0:
        flags.append(f"TRUNCATED_ELF_PROFILE({rt['trailing_bytes']}B)")
    if rt.get("gc_copies", 0) >= 10:
        flags.append(f"HIGH_GC_COPIES={rt['gc_copies']}")
    if (rec.get("peak_rss_mb") or 0.0) >= 4000.0:
        flags.append(f"NEAR_MEM_CAP({rec['peak_rss_mb']:.0f}MB)")
    if v.get("check_s", 0.0) > 2.0 and v.get("check_s", 0.0) > v.get("search_s", 0.0):
        flags.append(f"CHECK_DOMINATED({v['check_s']:.1f}s>{v.get('search_s', 0.0):.1f}s)")
    if v.get("decls", 0) > 0 and rec.get("other_s", 0.0) > 5.0 and rec.get("other_s", 0.0) > 0.5 * max(rec.get("wall_s", 0.0), 0.001):
        flags.append(f"HIGH_NON_VERIFY_OVERHEAD({rec['other_s']:.1f}s/{rec['wall_s']:.1f}s)")
    if (rec.get("host_load1") or 0.0) > 4.0:
        flags.append(f"NOISY_HOST(load={rec['host_load1']:.1f})")
    return flags


def latest_by_workload(records: list[dict]) -> dict[str, dict]:
    latest: dict[str, dict] = {}
    for rec in records:
        w = rec.get("workload")
        if w:
            latest[w] = rec
    return latest


def comparison_seconds(rec: dict) -> float:
    """Exclude setup, teardowns and unchanged replays when comparing edit latency."""
    if "proof_edit" in rec:
        return rec["proof_edit"]["median_s"]
    if "proof_warm" in rec:
        return rec["proof_warm"]["mean_single_proof_s"]
    return rec["wall_s"]


def comparable(a: dict, b: dict, *, strict: bool = False, max_load: float = 4.0) -> bool:
    if a.get("arch") and b.get("arch") and a.get("arch") != b.get("arch"):
        return False
    if a.get("proof_policy", "") != b.get("proof_policy", ""):
        return False
    if not all(a.get(k, {}).get("policy") == b.get(k, {}).get("policy")
               for k in ("proof_edit", "proof_warm")):
        return False
    if a.get("mod_cache") != b.get("mod_cache"):
        return False
    if strict:
        if not a.get("arch") or a.get("arch") != b.get("arch"):
            return False
        if a.get("dirty") or b.get("dirty"):
            return False
        for r in (a, b):
            load1 = r.get("host_load1")
            if load1 is not None and float(load1) > max_load:
                return False
    return True


def cmd_report(args: argparse.Namespace) -> int:
    paths = [Path(p) for p in args.log] if args.log else [DEFAULT_LOG]
    records = load_log(paths)
    if args.workload:
        records = [r for r in records if r.get("workload") == args.workload]
    if args.last and args.last > 0:
        records = records[-args.last :]
    if not records:
        print(f"perf report: no records found in {', '.join(str(p) for p in paths)}", file=sys.stderr)
        return 1

    latest = latest_by_workload(records)
    # Pareto buckets across latest snapshot per workload.
    buckets = defaultdict(float)
    all_decls: list[dict] = []
    view_cycles: dict[str, dict[str, int]] = {}
    alerts: list[tuple[str, list[str]]] = []

    for w, rec in sorted(latest.items()):
        v = rec.get("verify") or {}
        rt = rec.get("runtime") or {}
        buckets["check_cert"] += float(v.get("check_s", 0.0))
        buckets["proof_search"] += float(v.get("search_s", 0.0))
        buckets["extra_deps"] += float(v.get("extra_s", 0.0))
        buckets["edge_check"] += float(v.get("edges_s", 0.0))
        buckets["tests"] += float(v.get("tests_s", 0.0))
        buckets["other_overhead"] += float(rec.get("other_s", 0.0))
        for d in v.get("top_decls") or []:
            all_decls.append({**d, "workload": w})
        for vw in (rt.get("top_views") or []) + (rt.get("trapping_views") or []):
            slot = view_cycles.setdefault(vw["name"], {"calls": 0, "cycles": 0, "traps": 0})
            slot["calls"] = max(slot["calls"], int(vw["calls"]))
            slot["cycles"] = max(slot["cycles"], int(vw["cycles"]))
            slot["traps"] = max(slot["traps"], int(vw["traps"]))
        fl = detect_flags(rec)
        if fl:
            alerts.append((w, fl))

    tot_wall = sum(buckets.values()) or 1e-9
    pareto = sorted(
        [(k, round(val, 3), round(100.0 * val / tot_wall, 1)) for k, val in buckets.items()],
        key=lambda x: x[1],
        reverse=True,
    )
    # Deduplicate declarations by (module, decl), keeping the worst observed total_ms.
    worst_decl: dict[tuple[str, str], dict] = {}
    for d in all_decls:
        key = (d["module"], d["decl"])
        if key not in worst_decl or d["total_ms"] > worst_decl[key]["total_ms"]:
            worst_decl[key] = d
    top_decls = sorted(worst_decl.values(), key=lambda d: d["total_ms"], reverse=True)[: args.top]
    top_views = sorted(
        [{"name": k, **v} for k, v in view_cycles.items()],
        key=lambda r: (r["traps"] > 0, r["cycles"]),
        reverse=True,
    )[: args.top]

    # Auto-delta vs previous distinct compiler_sha256 for each workload.
    prev_deltas: list[dict] = []
    for w, cur in sorted(latest.items()):
        cur_sha = cur.get("compiler_sha256")
        prev = None
        for r in reversed(records):
            if r.get("ok") and r.get("workload") == w and r is not cur and comparable(cur, r) and r.get("compiler_sha256") != cur_sha:
                prev = r
                break
        if cur.get("ok") and prev and comparison_seconds(prev):
            pct = 100.0 * (comparison_seconds(cur) / comparison_seconds(prev) - 1)
            prev_deltas.append({
                "workload": w,
                "prev_wall_s": comparison_seconds(prev),
                "cur_wall_s": comparison_seconds(cur),
                "delta_pct": round(pct, 1),
                "prev_tag": prev.get("label") or prev.get("commit"),
                "cur_tag": cur.get("label") or cur.get("commit"),
            })

    if args.json:
        print(json.dumps({
            "records_read": len(records),
            "latest": latest,
            "pareto": [{"bucket": k, "seconds": s, "share_pct": p} for k, s, p in pareto],
            "alerts": [{"workload": w, "flags": fl} for w, fl in alerts],
            "top_decls": top_decls,
            "top_views": top_views,
            "compiler_deltas": prev_deltas,
        }, indent=2))
        return 0

    print(f"=== Latest Perf Snapshot ({len(latest)} workloads from {len(records)} log records) ===")
    print(f"{'workload':<20s} {'wall':>7s} {'search':>7s} {'check':>7s} {'other':>7s} {'rssMB':>7s} {'gc':>7s} {'traps':>5s} {'tag':<16s}")
    for w, rec in sorted(latest.items()):
        v = rec.get("verify") or {}
        rt = rec.get("runtime") or {}
        gc = f"{rt.get('gc_sweeps', '-')}/{rt.get('gc_copies', '-')}" if rt else "-"
        traps = str(rt.get("jit_traps", "-")) if rt else "-"
        tag = (rec.get("label") or rec.get("commit") or "")[:16]
        mark = "" if rec.get("ok") else "!"
        print(
            f"{w + mark:<20s} {rec['wall_s']:6.2f}s {v.get('search_s', 0.0):6.2f}s "
            f"{v.get('check_s', 0.0):6.2f}s {rec.get('other_s', 0.0):6.2f}s "
            f"{rec.get('peak_rss_mb', 0.0):7.1f} {gc:>7s} {traps:>5s} {tag:<16s}"
        )
        if "proof_edit" in rec:
            for name, row in rec["proof_edit"]["modules"].items():
                print(f"  -> {name} median edit={row['median_s']:.4f}s unchanged={row['unchanged_s']:.4f}s "
                      f"checked={row['checked']}")
        pw = rec.get("proof_warm")
        if pw:
            print(
                f"  -> warm_single_proof: preload={pw.get('preload_wall_s')}s "
                f"stdin={pw.get('mean_single_proof_s')}s ({pw.get('verified_experiments_per_hour')} exp/hr) "
                f"fresh_disk={pw.get('fresh_disk_cache_mean_s')}s ({pw.get('fresh_disk_cache_exp_per_hour')} exp/hr)"
            )

    print("\n=== Pareto Time-Sink Breakdown (latest snapshot sum) ===")
    for bucket, sec, pct in pareto:
        bar = "#" * int(round(pct / 4.0))
        print(f"  {bucket:<16s} {sec:7.2f}s  ({pct:5.1f}%)  {bar}")

    if alerts:
        print("\n=== Bottleneck & Cliff Flags ===")
        for w, fl in alerts:
            print(f"  {w:<20s} {', '.join(fl)}")

    if top_decls:
        print(f"\n=== Top {len(top_decls)} Slowest Declarations (post-hoc optimization targets) ===")
        for d in top_decls:
            print(
                f"  {d['total_ms']:8.1f}ms  (s={d['search_ms']:6.1f} c={d['check_ms']:6.1f} e={d['extra_ms']:5.1f})  "
                f"{d['module']}:{d['decl']}  [deps={d['deps']} stage={d['stage']}]"
            )

    if top_views:
        tot_vcyc = sum(vw["cycles"] for vw in top_views) or 1
        print(f"\n=== Top {len(top_views)} Native @x86 Views (peak cycles / traps) ===")
        for vw in top_views:
            trap_note = f"  !! TRAPS={vw['traps']}" if vw["traps"] else ""
            pct = 100.0 * vw["cycles"] / tot_vcyc
            cyc_s = f"{vw['cycles'] / 1e9:6.2f}G" if vw["cycles"] >= 1e9 else f"{vw['cycles'] / 1e6:6.1f}M"
            print(f"  {vw['name']:<26s} calls={vw['calls']:<9d} {cyc_s} cyc ({pct:4.1f}%){trap_note}")

    if prev_deltas:
        print("\n=== Delta vs Previous Compiler Build ===")
        for d in prev_deltas:
            sign = "+" if d["delta_pct"] >= 0 else ""
            flag = "  [REGRESSION]" if d["delta_pct"] > 10.0 else ("  [WIN]" if d["delta_pct"] < -10.0 else "")
            print(
                f"  {d['workload']:<20s} {d['prev_wall_s']:6.2f}s -> {d['cur_wall_s']:6.2f}s "
                f"({sign}{d['delta_pct']:.1f}%)  [{d['prev_tag']} -> {d['cur_tag']}]{flag}"
            )
    return 0


def match_selector(rec: dict, sel: str) -> bool:
    if rec.get("label") == sel:
        return True
    if (rec.get("commit") or "").startswith(sel):
        return True
    if (rec.get("compiler_sha256") or "").startswith(sel):
        return True
    return False


def cmd_diff(args: argparse.Namespace) -> int:
    records = load_log([args.log])
    base_map = latest_by_workload([r for r in records if match_selector(r, args.base)])
    head_map = latest_by_workload([r for r in records if match_selector(r, args.head)])
    shared = sorted(set(base_map) & set(head_map))
    if not shared:
        print(
            f"perf diff: no overlapping workloads for base={args.base!r} ({len(base_map)}) "
            f"and head={args.head!r} ({len(head_map)})",
            file=sys.stderr,
        )
        return 1

    print(f"=== Perf Diff: {args.base} -> {args.head} ({len(shared)} workloads) ===")
    print(f"{'workload':<20s} {'base':>8s} {'head':>8s} {'delta':>8s} {'chk_b':>7s} {'chk_h':>7s} {'rss_b':>7s} {'rss_h':>7s}")
    failed = False
    for w in shared:
        b, h = base_map[w], head_map[w]
        if not b.get("ok") or not h.get("ok"):
            print(f"{w:<20s} comparison unavailable (failed run)")
            failed = True
            continue
        if not comparable(b, h, strict=args.strict, max_load=args.max_load):
            print(f"{w:<20s} comparison unavailable (arch, policy, cache, dirty or load mismatch)")
            failed = True
            continue
        before, after = comparison_seconds(b), comparison_seconds(h)
        pct = 100.0 * (after - before) / max(before, 1e-6)
        sign = "+" if pct >= 0 else ""
        flag = "  !!" if pct > 10.0 else ("  *" if pct < -10.0 else "")
        bv, hv = b.get("verify") or {}, h.get("verify") or {}
        print(
            f"{w:<20s} {before:7.2f}s {after:7.2f}s {sign + f'{pct:.1f}%':>8s} "
            f"{bv.get('check_s', 0.0):6.2f}s {hv.get('check_s', 0.0):6.2f}s "
            f"{b.get('peak_rss_mb', 0.0):7.1f} {h.get('peak_rss_mb', 0.0):7.1f}{flag}"
        )
    return int(failed)


def build_parser() -> argparse.ArgumentParser:
    ap = argparse.ArgumentParser(description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter)
    sub = ap.add_subparsers(dest="cmd_name", required=True)

    p_run = sub.add_parser("run", help="Run fixed canary workloads and append telemetry")
    p_run.add_argument("--preset", choices=("quick", "edits", "full"), default="quick")
    p_run.add_argument("--only", help="Comma-separated subset of workload names")
    p_run.add_argument("--list", action="store_true", help="List available canary workloads")
    p_run.add_argument("--disp", type=Path, default=DEFAULT_DISP, help="Path to native disp binary")
    p_run.add_argument("--log", type=Path, default=DEFAULT_LOG, help="JSONL log path")
    p_run.add_argument("--label", help="Milestone label stored with each record")
    p_run.add_argument("--run-id", help="Optional swarm/gate run identifier")
    p_run.add_argument("--generation", type=int, help="Optional RSI generation index")
    p_run.add_argument("--cache-dir", type=Path, help="Override DISP_MOD_CACHE_DIR")
    p_run.add_argument("--isolated-cache", action="store_true", help="Use a fresh temp cache dir")
    p_run.add_argument("--mem-max", default="5G")
    p_run.add_argument("--swap-max", default="256M")
    p_run.add_argument("--timeout-s", type=int, help="Override per-workload timeout seconds")
    p_run.add_argument("--no-log", action="store_true", help="Do not append to perf log")
    p_run.add_argument("--json", action="store_true", help="Print JSON records to stdout")
    p_run.set_defaults(func=cmd_run)

    p_wrap = sub.add_parser("wrap", help="Wrap any command, stream live output, and log telemetry")
    p_wrap.add_argument("--name", help="Workload name in perf log (default: inferred)")
    p_wrap.add_argument("--label", help="Milestone label")
    p_wrap.add_argument("--run-id", help="Optional swarm/gate run identifier")
    p_wrap.add_argument("--generation", type=int, help="Optional RSI generation index")
    p_wrap.add_argument("--log", type=Path, default=DEFAULT_LOG, help="JSONL log path")
    p_wrap.add_argument("--elf-profile", choices=("auto", "on", "off"), default="auto")
    p_wrap.add_argument("--mem-max", default="5G")
    p_wrap.add_argument("--swap-max", default="256M")
    p_wrap.add_argument("--timeout-s", type=int, default=600)
    p_wrap.add_argument("--no-log", action="store_true")
    p_wrap.add_argument("cmd", nargs=argparse.REMAINDER, help="Command to run (prefix with --)")
    p_wrap.set_defaults(func=cmd_wrap)

    p_rep = sub.add_parser("report", help="Print Pareto breakdown, cliff flags, and slowest decls")
    p_rep.add_argument("--log", action="append", help="JSONL log path (repeatable)")
    p_rep.add_argument("--last", type=int, default=0, help="Only inspect last N records")
    p_rep.add_argument("--workload", help="Filter to one workload name")
    p_rep.add_argument("--top", type=int, default=10, help="Max slowest decls/views to show")
    p_rep.add_argument("--json", action="store_true")
    p_rep.set_defaults(func=cmd_report)

    p_diff = sub.add_parser("diff", help="Compare two labels, commits, or compiler SHA prefixes")
    p_diff.add_argument("base", help="Baseline label / commit / compiler SHA prefix")
    p_diff.add_argument("head", help="New label / commit / compiler SHA prefix")
    p_diff.add_argument("--log", type=Path, default=DEFAULT_LOG)
    p_diff.add_argument("--strict", action="store_true", help="Require matching arch, clean git state, and bounded host load")
    p_diff.add_argument("--max-load", type=float, default=4.0, help="Max host_load1 allowed under --strict")
    p_diff.set_defaults(func=cmd_diff)

    return ap


def main(argv: list[str] | None = None) -> int:
    parser = build_parser()
    args = parser.parse_args(argv)
    return int(args.func(args))


if __name__ == "__main__":
    raise SystemExit(main())
