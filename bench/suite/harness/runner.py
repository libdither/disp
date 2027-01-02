#!/usr/bin/env python
"""Cross-compiler randomized benchmark runner for bench/suite/.

Executes compile-time, incremental-edit, cold-disk, runtime, and JIT steady-state
benchmarks under multi-level randomization (blocks with Mytkowicz env-size
perturbation and fresh build paths; per-round Fisher-Yates order permutation;
embedded A/A control twin), cgroup v2 memory caps, CPU pinning, and PMU counters.
"""

from __future__ import annotations

import argparse
from dataclasses import dataclass
from datetime import datetime, timezone
import gzip
import hashlib
import json
import math
import os
from pathlib import Path
import random
import re
import shlex
import shutil
import subprocess
import sys
import tempfile
import time
from typing import Any

HARNESS_DIR = Path(__file__).resolve().parent
if str(HARNESS_DIR) not in sys.path:
    sys.path.insert(0, str(HARNESS_DIR))

from schema import (  # noqa: E402
    REPO_ROOT,
    RUNS_DIR,
    TASKS_DIR,
    VALID_PROFILES,
    VALID_TRACKS,
    BackendSpec,
    ImplSpec,
    LangSpec,
    ProfileSpec,
    TaskSpec,
    WorkloadSpec,
    backend_matches_impl,
    detect_machine_info,
    discover_impls,
    expand_template,
    load_all_langs,
    load_all_tasks,
    make_cell_id,
    probe_backend,
    resolve_disp_binary,
    sha256_bytes,
    sha256_file,
    sha256_files,
    source_metrics,
)

ALL_COMPILE_SCENARIOS = (
    "cold-build",
    "cold-disk",
    "incr-unchanged",
    "incr-leaf",
    "incr-shared",
    "check",
    "bad-edit",
)
DEFAULT_RUNTIME_COMPILE_SCENARIOS = ("cold-build", "check")
DEFAULT_SCALE_COMPILE_SCENARIOS = (
    "cold-build",
    "incr-unchanged",
    "incr-leaf",
    "incr-shared",
    "check",
    "bad-edit",
)
ITER_NS_RE = re.compile(r"^\s*ITER_NS\s+([0-9]+(?:\.[0-9]+)?)\s*$")
EMPTY_PMU: dict[str, int | float | None] = {
    "instructions": None,
    "cycles": None,
    "branch_instructions": None,
    "branch_misses": None,
    "cache_references": None,
    "cache_misses": None,
    "ref_cycles": None,
    "l1d_load_misses": None,
    "dtlb_load_misses": None,
    "itlb_load_misses": None,
    "page_faults": None,
    "context_switches": None,
    "cpu_migrations": None,
    "pmu_min_coverage": None,
    "pmu_hw_active": 0,
    "pmu_errno": None,
}


@dataclass
class HostCaps:
    machine: dict[str, Any]
    load1: float | None
    temp_sensor: Path | None
    temp_c: float | None
    freq_sensor: Path | None
    throttle_sensor: Path | None
    taskset_path: str | None
    pin_cpus: str
    pin0_cpu: int
    use_systemd: bool
    systemd_no_expand: bool
    use_pmu: bool
    use_pmu_extended: bool
    pmu_mode: str = "split"  # "split" (core4/aux4 non-multiplexed) | "legacy6" | "extended"
    strip_path: str | None = None
    disp_bin: Path | None = None


@dataclass
class RuntimeCell:
    cell_id: str
    task: TaskSpec
    lang: LangSpec
    backend: BackendSpec
    profile: ProfileSpec
    impl: ImplSpec
    toolchain_bin: Path


@dataclass
class ScaleCell:
    cell_id: str
    task: TaskSpec
    lang: LangSpec
    backend: BackendSpec
    profile: ProfileSpec
    track: str
    toolchain_bin: Path


def _split_list_arg(values: list[str] | None) -> list[str] | None:
    if not values:
        return None
    out: list[str] = []
    for item in values:
        for part in item.split(","):
            s = part.strip()
            if s and s not in out:
                out.append(s)
    return out or None


def _fisher_yates(items: list[Any], rng: random.Random) -> list[Any]:
    arr = list(items)
    for i in range(len(arr) - 1, 0, -1):
        j = rng.randrange(i + 1)
        arr[i], arr[j] = arr[j], arr[i]
    return arr


def _read_load1() -> float | None:
    try:
        return round(os.getloadavg()[0], 2)
    except OSError:
        return None


def _discover_temp_sensor() -> Path | None:
    preferred_hwmon = ("k10temp", "zenpower", "coretemp", "cpu_thermal", "soc_thermal")
    hwmon_root = Path("/sys/class/hwmon")
    fallback: Path | None = None
    if hwmon_root.is_dir():
        for dev in sorted(hwmon_root.iterdir()):
            temp_f = dev / "temp1_input"
            if not temp_f.is_file():
                continue
            try:
                val = int(temp_f.read_text().strip()) / 1000.0
                if not (0.0 < val < 130.0):
                    continue
            except (OSError, ValueError):
                continue
            try:
                name = (dev / "name").read_text().strip().lower()
            except OSError:
                name = ""
            if name in preferred_hwmon:
                return temp_f
            if fallback is None:
                fallback = temp_f

    tz_root = Path("/sys/class/thermal")
    if tz_root.is_dir():
        for zone in sorted(tz_root.iterdir()):
            temp_f = zone / "temp"
            if not temp_f.is_file():
                continue
            try:
                val = int(temp_f.read_text().strip()) / 1000.0
                if not (0.0 < val < 130.0):
                    continue
            except (OSError, ValueError):
                continue
            try:
                ztype = (zone / "type").read_text().strip().lower()
            except OSError:
                ztype = ""
            if any(k in ztype for k in ("pkg", "cpu", "core", "k10", "soc", "tctl", "x86")):
                return temp_f
            if fallback is None:
                fallback = temp_f
    return fallback


def _read_temp_c(sensor: Path | None) -> float | None:
    if sensor is None:
        return None
    try:
        val = int(sensor.read_text().strip()) / 1000.0
        if 0.0 < val < 130.0:
            return round(val, 1)
    except (OSError, ValueError):
        pass
    return None


def _first_pin_cpu(pin_cpus: str) -> int:
    m = re.search(r"\d+", pin_cpus or "")
    return int(m.group(0)) if m else 0


def _discover_freq_sensor(pin0: int) -> Path | None:
    p = Path(f"/sys/devices/system/cpu/cpu{pin0}/cpufreq/scaling_cur_freq")
    if p.is_file():
        try:
            int(p.read_text().strip())
            return p
        except (OSError, ValueError):
            pass
    return None


def _read_cpu_freq_khz(sensor: Path | None) -> int | None:
    if sensor is None:
        return None
    try:
        return int(sensor.read_text().strip())
    except (OSError, ValueError):
        return None


def _discover_throttle_sensor(pin0: int) -> Path | None:
    base = Path(f"/sys/devices/system/cpu/cpu{pin0}/thermal_throttle")
    for name in ("package_throttle_count", "core_throttle_count"):
        p = base / name
        if p.is_file():
            try:
                int(p.read_text().strip())
                return p
            except (OSError, ValueError):
                pass
    return None


def _read_throttle_count(sensor: Path | None) -> int | None:
    if sensor is None:
        return None
    try:
        return int(sensor.read_text().strip())
    except (OSError, ValueError):
        return None


def _read_proc_stat_cpu() -> tuple[int, int] | None:
    """Return (steal_ticks, total_ticks) from the aggregate /proc/stat 'cpu ' line."""
    try:
        with open("/proc/stat", "r", encoding="utf-8") as fh:
            for line in fh:
                if line.startswith("cpu "):
                    parts = line.split()
                    if len(parts) < 9:
                        return None
                    vals = [int(x) for x in parts[1:9]]
                    return vals[7], sum(vals)
    except (OSError, ValueError):
        pass
    return None


def _source_file_rel(path: Path) -> str:
    try:
        return path.resolve().relative_to(REPO_ROOT.resolve()).as_posix()
    except ValueError:
        return path.name


def _format_sample_output(data: bytes) -> str:
    if not data:
        return ""
    if data.startswith(b"P4\n") or b"\x00" in data[:4096]:
        return f"{len(data)} B"
    chunk = data[:4096]
    try:
        text = chunk.decode("utf-8")
    except UnicodeDecodeError:
        if len(data) > 4096:
            try:
                text = data[:4093].decode("utf-8")
            except UnicodeDecodeError:
                return f"{len(data)} B"
        else:
            return f"{len(data)} B"
    if any((ord(ch) < 32 and ch not in ("\t", "\n", "\r")) or ord(ch) == 127 for ch in text):
        return f"{len(data)} B"
    return text.strip()[:80].strip()


def _probe_pmu(
    measure_bin: Path,
    *,
    caps: HostCaps,
    mem_max: str,
    swap_max: str,
    no_pmu: bool,
) -> tuple[bool, str]:
    if no_pmu:
        return False, "disabled"
    probe_caps = HostCaps(
        machine=caps.machine,
        load1=caps.load1,
        temp_sensor=None,
        temp_c=None,
        freq_sensor=None,
        throttle_sensor=None,
        taskset_path=caps.taskset_path,
        pin_cpus=caps.pin_cpus,
        pin0_cpu=caps.pin0_cpu,
        use_systemd=caps.use_systemd,
        systemd_no_expand=caps.systemd_no_expand,
        use_pmu=True,
        use_pmu_extended=caps.use_pmu_extended,
        pmu_mode="split" if not caps.use_pmu_extended else "extended",
        strip_path=caps.strip_path,
        disp_bin=caps.disp_bin,
    )
    res = _invoke_measure(
        measure_bin,
        [sys.executable, "-c", "sum(range(10000))"],
        caps=probe_caps,
        env=dict(os.environ),
        mem_max=mem_max,
        swap_max=swap_max,
        timeout_s=15.0,
        allow_pmu=True,
        pmu_group="core4" if not caps.use_pmu_extended else "ext",
        capture_telemetry=False,
    )
    pmu = res.get("pmu") or {}
    hw_ok = bool(pmu.get("instructions") is not None or pmu.get("cycles") is not None)
    if hw_ok:
        return True, "ok"
    return False, f"perf_event_paranoid={caps.machine.get('perf_event_paranoid')},errno={pmu.get('pmu_errno')}"


def _probe_systemd(mem_max: str, swap_max: str) -> tuple[bool, bool]:
    if not shutil.which("systemd-run"):
        return False, False
    base = [
        "systemd-run",
        "--user",
        "--scope",
        "-q",
        "-p",
        f"MemoryMax={mem_max}",
        "-p",
        f"MemorySwapMax={swap_max}",
    ]
    for no_expand in (True, False):
        cmd = list(base)
        if no_expand:
            cmd.insert(3, "--expand-environment=no")
        cmd.extend(["--", "true"])
        try:
            r = subprocess.run(cmd, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, timeout=10)
            if r.returncode == 0:
                return True, no_expand
        except Exception:
            pass
    return False, False


def _compile_measure_helper(tmp_dir: Path) -> Path:
    src = HARNESS_DIR / "measure.c"
    if not src.is_file():
        raise RuntimeError(f"Missing measurement helper source: {src}")
    out = tmp_dir / "measure"
    candidates: list[str] = []
    for name in (os.environ.get("CC"), "cc", "gcc", "clang"):
        if not name:
            continue
        found = shutil.which(name)
        if found and found not in candidates:
            candidates.append(found)
    if not candidates:
        raise RuntimeError("No C compiler found (tried $CC, cc, gcc, clang) to build measure.c")

    errors: list[str] = []
    for cc in candidates:
        res = subprocess.run(
            [cc, "-O2", "-Wall", "-Wextra", "-o", str(out), str(src)],
            capture_output=True,
            text=True,
            timeout=60,
        )
        if res.returncode == 0 and out.is_file():
            return out
        errors.append(f"{cc}: {(res.stderr or res.stdout).strip()}")
    raise RuntimeError("Failed to compile measure.c:\n" + "\n".join(errors))


def _compute_harness_sha256() -> str:
    files = [
        HARNESS_DIR / "measure.c",
        HARNESS_DIR / "runner.py",
        HARNESS_DIR / "schema.py",
    ]
    return sha256_files([p for p in files if p.is_file()])


def _git_rev() -> str:
    try:
        return subprocess.check_output(
            ["git", "rev-parse", "HEAD"], cwd=REPO_ROOT, text=True, stderr=subprocess.DEVNULL, timeout=5
        ).strip()
    except Exception:
        return "unknown"


def _expand_env_map(
    env_map: dict[str, str],
    *,
    build_dir: Path | None = None,
    src_dir: Path | None = None,
    disp_bin: Path | None = None,
) -> dict[str, str]:
    global_cache = os.environ.get("BENCH_GLOBAL_CACHE_DIR") or (
        str(build_dir / "global-cache") if build_dir is not None else ""
    )
    mapping = {
        "{build_dir}": str(build_dir) if build_dir is not None else "",
        "{global_cache_dir}": global_cache,
        "{repo_root}": str(REPO_ROOT),
        "{src_dir}": str(src_dir) if src_dir is not None else "",
        "{disp_bin}": str(disp_bin) if disp_bin is not None else "",
    }
    out: dict[str, str] = {}
    for k, v in env_map.items():
        val = str(v)
        for ph, rep in mapping.items():
            if ph in val:
                val = val.replace(ph, rep)
        out[k] = val
    return out


def _build_env(
    backend: BackendSpec,
    profile: ProfileSpec,
    *,
    incremental: bool = False,
    build_dir: Path | None = None,
    src_dir: Path | None = None,
    disp_bin: Path | None = None,
    extra: dict[str, str] | None = None,
) -> dict[str, str]:
    env = dict(os.environ)
    cache_src = backend.incr_cache_env if (incremental and backend.incr_cache_env) else backend.cache_env
    env.update(_expand_env_map(cache_src, build_dir=build_dir, src_dir=src_dir, disp_bin=disp_bin))
    env.update(_expand_env_map(profile.env, build_dir=build_dir, src_dir=src_dir, disp_bin=disp_bin))
    if extra:
        env.update(extra)
    return env


def _expand_build_cmd(
    lang: LangSpec,
    profile: ProfileSpec,
    *,
    src: Path,
    srcs: list[Path],
    src_dir: Path,
    out: Path,
    build_dir: Path,
    disp_bin: Path | None,
    extra_flags: list[str] | None = None,
    incremental: bool = False,
    multi: bool = False,
    raw_disp_mode: bool = True,
) -> list[str]:
    if incremental and profile.incr_build_cmd:
        tmpl = profile.incr_build_cmd
    elif (multi or len(srcs) > 1) and profile.multi_build_cmd:
        tmpl = profile.multi_build_cmd
    else:
        tmpl = profile.build_cmd
    cmd = expand_template(
        tmpl,
        src=src,
        srcs=srcs,
        src_dir=src_dir,
        out=out,
        build_dir=build_dir,
        disp_bin=disp_bin,
        extra_flags=extra_flags,
    )
    if lang.id == "disp" and not raw_disp_mode:
        cmd = [tok for tok in cmd if tok != "--raw"]
    return cmd


def _expand_run_cmd(
    profile: ProfileSpec,
    *,
    src: Path,
    srcs: list[Path],
    src_dir: Path,
    out: Path,
    build_dir: Path,
    disp_bin: Path | None,
    extra_flags: list[str] | None = None,
    task_args: list[str] | None = None,
    jit_iters: int | None = None,
) -> list[str]:
    tmpl = profile.run_jit_warmup_cmd if (jit_iters and profile.run_jit_warmup_cmd) else profile.run_cmd
    has_task_args_ph = "{task_args}" in tmpl
    cmd = expand_template(
        tmpl,
        src=src,
        srcs=srcs,
        src_dir=src_dir,
        out=out,
        build_dir=build_dir,
        disp_bin=disp_bin,
        extra_flags=extra_flags,
        iters=jit_iters,
        task_args=task_args,
    )
    if not has_task_args_ph and task_args:
        cmd.extend(task_args)
    return cmd


def _stage_impl_sources(impl: ImplSpec, dest_dir: Path) -> tuple[Path, list[Path], Path]:
    """Copy local impl files into dest_dir; keep repo source_ref files in place for relative imports."""
    try:
        rel_entry = impl.entry.relative_to(impl.root_dir)
        is_local = all(s.is_relative_to(impl.root_dir) for s in impl.sources)
    except ValueError:
        rel_entry = None
        is_local = False

    if not is_local or rel_entry is None:
        return impl.entry, list(impl.sources), impl.entry.parent

    dest_dir.mkdir(parents=True, exist_ok=True)
    for item in impl.root_dir.iterdir():
        if item.name == "impl.toml":
            continue
        target = dest_dir / item.name
        if item.is_dir():
            shutil.copytree(item, target, dirs_exist_ok=True)
        elif item.is_file():
            shutil.copy2(item, target)
    staged_entry = dest_dir / rel_entry
    staged_sources = [dest_dir / s.relative_to(impl.root_dir) for s in impl.sources]
    return staged_entry, staged_sources, dest_dir


def _binary_metrics(bin_path: Path, strip_path: str | None, tmp_dir: Path) -> dict[str, Any]:
    if not bin_path.is_file():
        return {"binary_sha256": None, "binary_bytes": None, "stripped_bytes": None}
    data = bin_path.read_bytes()
    b_sha = sha256_bytes(data)
    b_size = len(data)
    stripped_size: int | None = b_size
    if strip_path and data[:4] == b"\x7fELF":
        tmp_copy = tmp_dir / f"strip_{os.getpid()}_{time.monotonic_ns()}"
        try:
            shutil.copy2(bin_path, tmp_copy)
            os.chmod(tmp_copy, 0o755)
            r = subprocess.run(
                [strip_path, "--strip-all", str(tmp_copy)],
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
                timeout=30,
            )
            if r.returncode == 0 and tmp_copy.is_file():
                stripped_size = tmp_copy.stat().st_size
        except Exception:
            pass
        finally:
            try:
                tmp_copy.unlink(missing_ok=True)
            except OSError:
                pass
    return {"binary_sha256": b_sha, "binary_bytes": b_size, "stripped_bytes": stripped_size}


def _invoke_measure(
    measure_bin: Path,
    cmd: list[str],
    *,
    caps: HostCaps,
    env: dict[str, str],
    mem_max: str,
    swap_max: str,
    timeout_s: float,
    env_pad: int = 0,
    stdin_path: Path | None = None,
    stdout_path: Path | None = None,
    stderr_path: Path | None = None,
    cwd: Path | None = None,
    fadvise_paths: list[Path] | None = None,
    allow_pmu: bool = True,
    pmu_group: str | None = None,
    allow_pin: bool = True,
    capture_telemetry: bool = True,
) -> dict[str, Any]:
    m_cmd: list[str] = [str(measure_bin), "--pad", str(env_pad)]
    if stdin_path is not None:
        m_cmd.extend(["--stdin", str(stdin_path)])
    if stdout_path is not None:
        m_cmd.extend(["--stdout", str(stdout_path)])
    if stderr_path is not None:
        m_cmd.extend(["--stderr", str(stderr_path)])
    if cwd is not None:
        m_cmd.extend(["--cwd", str(cwd)])
    if fadvise_paths:
        seen: set[str] = set()
        for p in fadvise_paths:
            sp = str(p)
            if sp and sp not in seen:
                seen.add(sp)
                m_cmd.extend(["--fadvise", sp])
    if allow_pmu and caps.use_pmu:
        if caps.use_pmu_extended or caps.pmu_mode == "extended" or pmu_group == "ext":
            m_cmd.append("--pmu-extended")
        elif pmu_group in ("core4", "aux4", "core6"):
            m_cmd.extend(["--pmu-group", pmu_group])
        elif caps.pmu_mode == "legacy6":
            m_cmd.extend(["--pmu-group", "core6"])
        else:
            m_cmd.extend(["--pmu-group", "core4"])
    if caps.use_systemd:
        m_cmd.append("--cgroup-peak")
    if timeout_s > 0:
        m_cmd.extend(["--timeout", str(timeout_s)])
    m_cmd.append("--")
    m_cmd.extend(cmd)

    inner: list[str] = m_cmd
    if allow_pin and caps.pin_cpus and caps.taskset_path:
        inner = [caps.taskset_path, "-c", caps.pin_cpus, *inner]

    if caps.use_systemd:
        full_cmd = ["systemd-run", "--user", "--scope"]
        if caps.systemd_no_expand:
            full_cmd.append("--expand-environment=no")
        full_cmd.extend(
            [
                "-q",
                "-p",
                f"MemoryMax={mem_max}",
                "-p",
                f"MemorySwapMax={swap_max}",
                "--",
            ]
        )
        if caps.systemd_no_expand:
            full_cmd.extend(inner)
        else:
            full_cmd.extend(tok.replace("$", "$$") for tok in inner)
    else:
        full_cmd = inner

    freq_before: int | None = None
    temp_before: float | None = None
    throttle_before: int | None = None
    stat_before: tuple[int, int] | None = None
    if capture_telemetry:
        freq_before = _read_cpu_freq_khz(caps.freq_sensor)
        temp_before = _read_temp_c(caps.temp_sensor)
        throttle_before = _read_throttle_count(caps.throttle_sensor)
        stat_before = _read_proc_stat_cpu()

    outer_timeout = (timeout_s + 30.0) if timeout_s > 0 else None
    proc: subprocess.CompletedProcess[str] | None = None
    timed_out_outer = False
    try:
        proc = subprocess.run(
            full_cmd,
            env=env,
            capture_output=True,
            text=True,
            timeout=outer_timeout,
        )
    except subprocess.TimeoutExpired:
        timed_out_outer = True

    telemetry: dict[str, Any] = {
        "cpu_freq_before_khz": freq_before,
        "cpu_freq_after_khz": None,
        "cpu_temp_before_c": temp_before,
        "cpu_temp_after_c": None,
        "thermal_throttle_delta": None,
        "host_steal_pct": None,
    }
    if capture_telemetry:
        freq_after = _read_cpu_freq_khz(caps.freq_sensor)
        temp_after = _read_temp_c(caps.temp_sensor)
        throttle_after = _read_throttle_count(caps.throttle_sensor)
        stat_after = _read_proc_stat_cpu()
        throttle_delta: int | None = None
        if throttle_before is not None and throttle_after is not None:
            throttle_delta = max(0, throttle_after - throttle_before)
        steal_pct: float | None = None
        if stat_before is not None and stat_after is not None:
            d_steal = stat_after[0] - stat_before[0]
            d_total = stat_after[1] - stat_before[1]
            if d_total > 0 and d_steal >= 0:
                steal_pct = round((d_steal / d_total) * 100.0, 4)
        telemetry["cpu_freq_after_khz"] = freq_after
        telemetry["cpu_temp_after_c"] = temp_after
        telemetry["thermal_throttle_delta"] = throttle_delta
        telemetry["host_steal_pct"] = steal_pct

    if timed_out_outer or proc is None:
        return {
            "wall_ns": int(timeout_s * 1e9) if timeout_s > 0 else None,
            "cpu_user_us": None,
            "cpu_sys_us": None,
            "peak_rss_kib": None,
            "cgroup_mem_peak_kib": None,
            "min_flt": None,
            "maj_flt": None,
            "nvcsw": None,
            "nivcsw": None,
            "exit_code": 124,
            "timed_out": True,
            "pmu": dict(EMPTY_PMU),
            **telemetry,
        }

    for line in reversed(proc.stdout.splitlines()):
        s = line.strip()
        if s.startswith("{") and s.endswith("}"):
            try:
                parsed = json.loads(s)
                if "wall_ns" in parsed and "exit_code" in parsed:
                    parsed.setdefault("cgroup_mem_peak_kib", None)
                    parsed.setdefault("min_flt", None)
                    parsed.setdefault("maj_flt", None)
                    parsed.setdefault("nvcsw", None)
                    parsed.setdefault("nivcsw", None)
                    parsed.setdefault("pmu", dict(EMPTY_PMU))
                    parsed.update(telemetry)
                    return parsed
            except json.JSONDecodeError:
                pass

    return {
        "wall_ns": None,
        "cpu_user_us": None,
        "cpu_sys_us": None,
        "peak_rss_kib": None,
        "cgroup_mem_peak_kib": None,
        "min_flt": None,
        "maj_flt": None,
        "nvcsw": None,
        "nivcsw": None,
        "exit_code": proc.returncode if proc.returncode != 0 else 1,
        "timed_out": False,
        "pmu": dict(EMPTY_PMU),
        **telemetry,
    }


def _pmu_group_for_round(caps: HostCaps, round_idx: int) -> str | None:
    if not caps.use_pmu:
        return None
    if caps.use_pmu_extended or caps.pmu_mode == "extended":
        return "ext"
    if caps.pmu_mode == "legacy6":
        return "core6"
    return "core4" if (round_idx % 2 == 0) else "aux4"


def _wait_quiet_between_blocks(args: argparse.Namespace) -> None:
    """Optionally pause between blocks when transient host load spikes above threshold."""
    wait_s = float(getattr(args, "wait_quiet_s", 0.0) or 0.0)
    if args.allow_noisy or wait_s <= 0:
        return
    limit = min(args.max_load, 1.5) if args.strict_host else args.max_load
    deadline = time.monotonic() + wait_s
    while True:
        ld = _read_load1()
        if ld is None or ld <= limit:
            return
        rem = deadline - time.monotonic()
        if rem <= 0:
            print(f"[runner] WARN inter-block host load1={ld:.2f} still > {limit:.2f} after {wait_s:.0f}s wait", file=sys.stderr)
            return
        print(f"[runner] pausing for quiet host (load1={ld:.2f} > {limit:.2f}; {rem:.0f}s left)", file=sys.stderr)
        time.sleep(min(3.0, rem))


def _block_needs_more_rounds(cell_wall_ns: dict[str, list[int]], target_ci_pct: float) -> bool:
    """Return True if any cell's intra-block relative 95% CI half-width exceeds target_ci_pct."""
    if target_ci_pct <= 0:
        return False
    for vals in cell_wall_ns.values():
        clean = sorted(v for v in vals if v is not None and v > 0)
        n = len(clean)
        if n < 3:
            continue
        med = clean[n // 2] if (n % 2 == 1) else 0.5 * (clean[n // 2 - 1] + clean[n // 2])
        if med <= 0:
            continue
        mean = sum(clean) / n
        var = sum((v - mean) ** 2 for v in clean) / max(1, n - 1)
        half_width_pct = (1.96 * (var ** 0.5) / (n ** 0.5)) / med * 100.0
        if half_width_pct > target_ci_pct:
            return True
    return False


def _jit_tail_cv_pct(iter_ns_vals: list[int]) -> float | None:
    """Compute coefficient of variation (%) over the second half of a JIT iteration series."""
    n = len(iter_ns_vals)
    if n < 4:
        return None
    tail = [v for v in iter_ns_vals[n // 2 :] if v > 0]
    if len(tail) < 2:
        return None
    mean = sum(tail) / len(tail)
    if mean <= 0:
        return None
    var = sum((v - mean) ** 2 for v in tail) / (len(tail) - 1)
    return (var ** 0.5) / mean * 100.0


def _make_trial_row(
    *,
    kind: str,
    phase: str,
    cell_id: str,
    task: str,
    lang: str,
    backend: str,
    profile: str,
    track: str,
    variant: str = "",
    workload: str,
    scale_n: int | None,
    block: int,
    round_idx: int,
    order_in_round: int,
    env_pad_bytes: int,
    is_aa_twin: bool,
    meas: dict[str, Any],
    caps: HostCaps,
) -> dict[str, Any]:
    pmu_in = meas.get("pmu") or {}
    pmu = {
        k: (pmu_in.get(k) if pmu_in.get(k) is not None else default)
        for k, default in EMPTY_PMU.items()
    }
    temp_after = meas.get("cpu_temp_after_c")
    if temp_after is None and "cpu_temp_after_c" not in meas:
        temp_after = _read_temp_c(caps.temp_sensor)
    return {
        "kind": kind,
        "phase": phase,
        "cell_id": cell_id,
        "task": task,
        "lang": lang,
        "backend": backend,
        "profile": profile,
        "track": track,
        **({"variant": variant} if variant else {}),
        "workload": workload,
        "scale_n": scale_n,
        "block": block,
        "round": round_idx,
        "order_in_round": order_in_round,
        "env_pad_bytes": env_pad_bytes,
        "is_aa_twin": is_aa_twin,
        "wall_ns": meas.get("wall_ns"),
        "cpu_user_us": meas.get("cpu_user_us"),
        "cpu_sys_us": meas.get("cpu_sys_us"),
        "peak_rss_kib": meas.get("peak_rss_kib"),
        "cgroup_mem_peak_kib": meas.get("cgroup_mem_peak_kib"),
        "min_flt": meas.get("min_flt"),
        "maj_flt": meas.get("maj_flt"),
        "nvcsw": meas.get("nvcsw"),
        "nivcsw": meas.get("nivcsw"),
        "pmu": pmu,
        "exit_code": int(meas.get("exit_code", 1)),
        "host_load1": _read_load1(),
        "cpu_temp_c": temp_after,
        "cpu_temp_before_c": meas.get("cpu_temp_before_c"),
        "cpu_temp_after_c": temp_after,
        "cpu_freq_before_khz": meas.get("cpu_freq_before_khz"),
        "cpu_freq_after_khz": meas.get("cpu_freq_after_khz"),
        "thermal_throttle_delta": meas.get("thermal_throttle_delta"),
        "host_steal_pct": meas.get("host_steal_pct"),
    }


class OracleCache:
    """Computes and caches expected task outputs from task.toml or oracle.py."""

    def __init__(self) -> None:
        self._runtime: dict[tuple[str, str], tuple[str | None, bytes | None]] = {}
        self._scale: dict[tuple[str, str, int, str], bytes | None] = {}

    def _run_oracle(self, oracle_path: Path, args: list[str], stdin_path: Path | None = None) -> bytes | None:
        if not oracle_path.is_file():
            return None
        try:
            if stdin_path and stdin_path.is_file():
                with stdin_path.open("rb") as fh:
                    res = subprocess.run(
                        [sys.executable, str(oracle_path), *args],
                        stdin=fh,
                        capture_output=True,
                        timeout=120,
                    )
            else:
                res = subprocess.run(
                    [sys.executable, str(oracle_path), *args],
                    stdin=subprocess.DEVNULL,
                    capture_output=True,
                    timeout=120,
                )
            if res.returncode == 0:
                return res.stdout
        except Exception:
            pass
        return None

    def verify_runtime(
        self, task: TaskSpec, workload: WorkloadSpec, stdin_path: Path | None, actual_path: Path
    ) -> bool:
        if not actual_path.is_file():
            return False
        actual = actual_path.read_bytes()
        key = (task.id, workload.name)
        if key not in self._runtime:
            if workload.expected_sha256 and task.compare_mode == "exact":
                self._runtime[key] = (workload.expected_sha256, None)
            else:
                oracle_args = ["run"]
                if workload.arg:
                    oracle_args.append(workload.arg)
                exp = self._run_oracle(task.oracle_path, oracle_args, stdin_path=stdin_path)
                exp_sha = sha256_bytes(exp) if exp is not None else workload.expected_sha256
                self._runtime[key] = (exp_sha, exp)

        exp_sha, exp_bytes = self._runtime[key]
        if task.compare_mode == "float_lines" and exp_bytes is not None:
            exp_lines = exp_bytes.decode("utf-8", errors="replace").splitlines()
            act_lines = actual.decode("utf-8", errors="replace").splitlines()
            if len(exp_lines) != len(act_lines):
                return False
            for el, al in zip(exp_lines, act_lines):
                try:
                    ev = float(el.strip())
                    av = float(al.strip())
                    if not math.isclose(av, ev, rel_tol=task.float_rtol, abs_tol=task.float_rtol):
                        return False
                except ValueError:
                    if el.strip() != al.strip():
                        return False
            return True

        if exp_sha is not None:
            return sha256_bytes(actual) == exp_sha
        return True

    def verify_scale(
        self, task: TaskSpec, seed_arg: str, funcs: int, edit: str, actual_path: Path
    ) -> bool:
        if not actual_path.is_file():
            return False
        key = (task.id, seed_arg, funcs, edit)
        if key not in self._scale:
            self._scale[key] = self._run_oracle(
                task.oracle_path, ["run", seed_arg, "--funcs", str(funcs), "--edit", edit]
            )
        exp = self._scale[key]
        if exp is None:
            return False
        return actual_path.read_bytes() == exp


def _emit_scale_sources(
    emitter: Path, funcs: int, modules: int, out_dir: Path, edit: str, seed: int = 0
) -> dict[str, Any]:
    cmd = [
        sys.executable, str(emitter), "--funcs", str(funcs), "--modules", str(modules),
        "--out-dir", str(out_dir), "--edit", edit,
    ]
    if "--seed" in emitter.read_text():
        cmd.extend(["--seed", str(seed)])
    res = subprocess.run(
        cmd,
        env={**os.environ, "DISP_STRESS_SEED": str(seed)},
        capture_output=True,
        text=True,
        timeout=60,
    )
    if res.returncode != 0:
        raise RuntimeError(f"stress_emitter failed ({emitter}, edit={edit}): {res.stderr.strip()}")
    for line in reversed(res.stdout.splitlines()):
        s = line.strip()
        if s.startswith("{") and s.endswith("}"):
            return json.loads(s)
    raise RuntimeError(f"stress_emitter returned no JSON manifest: {emitter}")


def _snapshot_file_state(paths: list[Path]) -> dict[Path, tuple[int, str]]:
    snap: dict[Path, tuple[int, str]] = {}
    for p in paths:
        if p.is_file():
            try:
                snap[p] = (p.stat().st_mtime_ns, sha256_file(p))
            except OSError:
                pass
    return snap


def _ensure_modified_mtimes_advance(before: dict[Path, tuple[int, str]], paths: list[Path]) -> None:
    """Guarantee modified files advance mtime strictly without setting future timestamps."""
    needs_bump: list[Path] = []
    for p in paths:
        if not p.is_file() or p not in before:
            continue
        prev_ns, prev_sha = before[p]
        try:
            if sha256_file(p) != prev_sha and p.stat().st_mtime_ns <= prev_ns:
                needs_bump.append(p)
        except OSError:
            pass
    if needs_bump:
        time.sleep(0.005)
        now_ns = time.time_ns()
        for p in needs_bump:
            try:
                os.utime(p, ns=(now_ns, now_ns))
            except OSError:
                pass


def _resolve_workload(task: TaskSpec, workload_name: str) -> WorkloadSpec:
    if workload_name in task.workloads:
        return task.workloads[workload_name]
    return WorkloadSpec(name=workload_name, arg=task.default_arg)


class StdinCache:
    """Resolves static or generated stdin inputs once per campaign."""

    def __init__(self, campaign_tmp: Path) -> None:
        self._campaign_tmp = campaign_tmp
        self._generated: dict[tuple[str, str], tuple[Path, str]] = {}
        self._static_sha: dict[Path, str] = {}

    def resolve(self, task: TaskSpec, workload: WorkloadSpec) -> tuple[Path | None, str | None]:
        if workload.stdin_file:
            p = (task.root_dir / workload.stdin_file).resolve()
            if not p.is_file():
                raise RuntimeError(f"Missing stdin_file for {task.id}/{workload.name}: {p}")
            sha = self._static_sha.get(p)
            if sha is None:
                sha = sha256_file(p)
                self._static_sha[p] = sha
            if workload.stdin_sha256 and sha != workload.stdin_sha256:
                raise RuntimeError(
                    f"stdin_sha256 mismatch for {task.id}/{workload.name}: "
                    f"expected {workload.stdin_sha256}, got {sha}"
                )
            return p, sha

        gen = workload.stdin_generator or task.stdin_generator
        arg = workload.stdin_arg
        if not gen or arg is None or arg == "":
            return None, None

        key = (gen, arg)
        if key not in self._generated:
            oracle_p = TASKS_DIR / gen / "oracle.py"
            if not oracle_p.is_file():
                raise RuntimeError(
                    f"Missing stdin_generator oracle for {task.id}/{workload.name}: {oracle_p}"
                )
            safe_gen = re.sub(r"[^A-Za-z0-9._-]+", "_", gen)
            safe_arg = re.sub(r"[^A-Za-z0-9._-]+", "_", arg)
            out_p = self._campaign_tmp / f"stdin_{safe_gen}_{safe_arg}.bin"
            cmd = [sys.executable, str(oracle_p), "run", *shlex.split(arg)]
            res = subprocess.run(cmd, capture_output=True, timeout=120)
            if res.returncode != 0:
                err = res.stderr.decode("utf-8", errors="replace").strip()
                raise RuntimeError(
                    f"stdin_generator failed ({gen} {arg}, rc={res.returncode}): {err}"
                )
            out_p.write_bytes(res.stdout)
            sha = sha256_bytes(res.stdout)
            self._generated[key] = (out_p, sha)

        out_p, sha = self._generated[key]
        if workload.stdin_sha256 and sha != workload.stdin_sha256:
            raise RuntimeError(
                f"stdin_sha256 mismatch for {task.id}/{workload.name} "
                f"(generator {gen} {arg}): expected {workload.stdin_sha256}, got {sha}"
            )
        return out_p, sha


def _resolve_stdin(
    task: TaskSpec,
    workload: WorkloadSpec,
    campaign_tmp: Path,
    stdin_cache: StdinCache | None = None,
) -> tuple[Path | None, str | None]:
    cache = stdin_cache if stdin_cache is not None else StdinCache(campaign_tmp)
    return cache.resolve(task, workload)


def _allowed_extra_flags(impl: ImplSpec) -> list[str]:
    if impl.track == "strict-algo":
        return []
    return list(impl.extra_flags)


def _has_parallel_badge(impl: ImplSpec) -> bool:
    return impl.track == "tuned" and any(b in ("par", "gpu") or b.startswith("par:") for b in impl.badges)


def _load_verified_cache(
    cache_dir: Path,
    *,
    workload: str,
    harness_sha256: str | None = None,
) -> set[tuple[str, str, str]]:
    """Index verified cells from prior shards by (cell_id, source_sha256, toolchain_binary_sha256)."""
    cached: set[tuple[str, str, str]] = set()
    if not cache_dir.exists():
        return cached
    for mf_path in sorted(cache_dir.rglob("manifest.json")):
        try:
            mf = json.loads(mf_path.read_text(encoding="utf-8"))
        except Exception:
            continue
        cfg = mf.get("config") or {}
        if cfg.get("workload_profile") != workload:
            continue
        if harness_sha256 is not None and mf.get("harness_sha256") != harness_sha256:
            continue
        toolchains = mf.get("toolchains") or {}
        for cid, meta in (mf.get("cells") or {}).items():
            if not isinstance(meta, dict) or meta.get("verified") is not True:
                continue
            src_sha = meta.get("source_sha256")
            if not src_sha:
                continue
            parts = cid.split(":")
            tc_sha = ""
            if len(parts) >= 3:
                tc_sha = str((toolchains.get(f"{parts[1]}:{parts[2]}") or {}).get("binary_sha256") or "")
            cached.add((cid, str(src_sha), tc_sha))
    return cached


def _run_runtime_task(
    task: TaskSpec,
    cells: list[RuntimeCell],
    *,
    args: argparse.Namespace,
    caps: HostCaps,
    measure_bin: Path,
    campaign_tmp: Path,
    rng: random.Random,
    oracle: OracleCache,
    raw_fh: Any,
    manifest_cells: dict[str, dict[str, Any]],
    compile_scenarios: list[str],
    stdin_cache: StdinCache | None = None,
    primed_global_caches: set[tuple[str, str, str]] | None = None,
) -> None:
    workload = _resolve_workload(task, args.workload)
    task_args = shlex.split(workload.arg) if workload.arg.strip() else []
    stdin_path, stdin_sha256 = _resolve_stdin(task, workload, campaign_tmp, stdin_cache=stdin_cache)

    def write_row(row: dict[str, Any]) -> None:
        raw_fh.write(json.dumps(row, separators=(",", ":")) + "\n")
        raw_fh.flush()

    # Initialize manifest cell entries with source metrics and provenance.
    for cell in cells:
        s_met = source_metrics(cell.impl.sources)
        manifest_cells.setdefault(
            cell.cell_id,
            {
                "source_file": _source_file_rel(cell.impl.entry),
                "source_sha256": sha256_files(cell.impl.sources),
                "gz_bytes": s_met["gz_bytes"],
                "loc": s_met["loc"],
                "token_count": s_met["token_count"],
                "binary_sha256": None,
                "binary_bytes": None,
                "stripped_bytes": None,
                "verified": None,
                "stdout_sha256": None,
                "stdin_sha256": stdin_sha256,
                "sample_output": None,
                "badges": list(cell.impl.badges),
                **({"variant": cell.impl.variant} if cell.impl.variant else {}),
            },
        )
        if stdin_sha256 is not None:
            manifest_cells[cell.cell_id]["stdin_sha256"] = stdin_sha256

    block_bins_root = campaign_tmp / "block_bins"
    cached_block_bins: dict[tuple[str, int], Path] = {}

    try:
        # 1. Compile scenarios for this runtime task (cold-build, cold-disk, check).
        if not args.skip_compile:
            rt_compile_phases = [s for s in compile_scenarios if s in ("cold-build", "cold-disk", "check")]
            for phase in rt_compile_phases:
                if phase == "check":
                    eligible = [c for c in cells if c.profile.kind == "check" and c.profile.build_cmd]
                else:
                    eligible = [c for c in cells if c.profile.kind == "compile" and c.profile.build_cmd]
                if not eligible:
                    continue

                # Prime shared global caches (Go GOCACHE, Zig stdlib cache) once untimed so
                # the first runtime task's cold-build never includes stdlib compilation.
                if phase != "cold-disk":
                    if primed_global_caches is None:
                        primed_global_caches = set()
                    for cell in eligible:
                        pkey = (cell.lang.id, cell.backend.id, cell.profile.name)
                        if pkey in primed_global_caches or not _uses_global_cache(cell.backend, cell.profile):
                            continue
                        p_dir = campaign_tmp / f"cprime_{task.id}_{cell.lang.id}_{cell.backend.id}_{cell.profile.name}"
                        try:
                            src_d = p_dir / "src"
                            bld_d = p_dir / "build"
                            bld_d.mkdir(parents=True, exist_ok=True)
                            entry, srcs, cwd_d = _stage_impl_sources(cell.impl, src_d)
                            out_p = bld_d / "prime_bin"
                            cmd = _expand_build_cmd(
                                cell.lang,
                                cell.profile,
                                src=entry,
                                srcs=srcs,
                                src_dir=cwd_d,
                                out=out_p,
                                build_dir=bld_d,
                                disp_bin=caps.disp_bin,
                                extra_flags=_allowed_extra_flags(cell.impl),
                                raw_disp_mode=cell.impl.raw_disp_mode,
                            )
                            env = _build_env(
                                cell.backend,
                                cell.profile,
                                build_dir=bld_d,
                                src_dir=cwd_d,
                                disp_bin=caps.disp_bin,
                            )
                            p_res = _invoke_measure(
                                measure_bin,
                                cmd,
                                caps=caps,
                                env=env,
                                mem_max=args.mem_max,
                                swap_max=args.swap_max,
                                timeout_s=args.timeout,
                                cwd=cwd_d,
                                allow_pmu=False,
                                capture_telemetry=False,
                            )
                            if p_res.get("exit_code") == 0:
                                primed_global_caches.add(pkey)
                        finally:
                            shutil.rmtree(p_dir, ignore_errors=True)

                # Unrecorded warmup before blocks (skip for cold-disk to preserve cold page cache).
                if phase != "cold-disk" and args.warmups > 0:
                    for cell in eligible:
                        for w in range(args.warmups):
                            w_dir = campaign_tmp / f"cw_{task.id}_{phase}_{w}"
                            try:
                                src_d = w_dir / "src"
                                bld_d = w_dir / "build"
                                bld_d.mkdir(parents=True, exist_ok=True)
                                entry, srcs, cwd_d = _stage_impl_sources(cell.impl, src_d)
                                out_p = bld_d / "bench_bin"
                                cmd = _expand_build_cmd(
                                    cell.lang,
                                    cell.profile,
                                    src=entry,
                                    srcs=srcs,
                                    src_dir=cwd_d,
                                    out=out_p,
                                    build_dir=bld_d,
                                    disp_bin=caps.disp_bin,
                                    extra_flags=_allowed_extra_flags(cell.impl),
                                    raw_disp_mode=cell.impl.raw_disp_mode,
                                )
                                env = _build_env(
                                    cell.backend,
                                    cell.profile,
                                    build_dir=bld_d,
                                    src_dir=cwd_d,
                                    disp_bin=caps.disp_bin,
                                )
                                _invoke_measure(
                                    measure_bin,
                                    cmd,
                                    caps=caps,
                                    env=env,
                                    mem_max=args.mem_max,
                                    swap_max=args.swap_max,
                                    timeout_s=args.timeout,
                                    cwd=cwd_d,
                                    allow_pmu=False,
                                    capture_telemetry=False,
                                )
                            finally:
                                shutil.rmtree(w_dir, ignore_errors=True)

                schedule_base: list[tuple[RuntimeCell, bool]] = [(c, False) for c in eligible]
                if args.aa_control:
                    schedule_base.append((eligible[0], True))

                c_rounds = args.compile_rounds or args.rounds
                for block in range(args.blocks):
                    env_pad = rng.randint(0, args.env_pad_max) if args.env_pad_max > 0 else 0
                    for rnd in range(c_rounds):
                        perm = _fisher_yates(schedule_base, rng)
                        for order_idx, (cell, is_twin) in enumerate(perm):
                            t_dir = campaign_tmp / f"c_{task.id}_{phase}_b{block}_r{rnd}_o{order_idx}"
                            try:
                                src_d = t_dir / "src"
                                bld_d = t_dir / "build"
                                bld_d.mkdir(parents=True, exist_ok=True)
                                entry, srcs, cwd_d = _stage_impl_sources(cell.impl, src_d)
                                out_p = bld_d / "bench_bin"
                                cmd = _expand_build_cmd(
                                    cell.lang,
                                    cell.profile,
                                    src=entry,
                                    srcs=srcs,
                                    src_dir=cwd_d,
                                    out=out_p,
                                    build_dir=bld_d,
                                    disp_bin=caps.disp_bin,
                                    extra_flags=_allowed_extra_flags(cell.impl),
                                    raw_disp_mode=cell.impl.raw_disp_mode,
                                )
                                env = _build_env(
                                    cell.backend,
                                    cell.profile,
                                    build_dir=bld_d,
                                    src_dir=cwd_d,
                                    disp_bin=caps.disp_bin,
                                )
                                fadvise = ([cell.toolchain_bin, *srcs] if phase == "cold-disk" else None)
                                meas = _invoke_measure(
                                    measure_bin,
                                    cmd,
                                    caps=caps,
                                    env=env,
                                    mem_max=args.mem_max,
                                    swap_max=args.swap_max,
                                    timeout_s=args.timeout,
                                    env_pad=env_pad,
                                    cwd=cwd_d,
                                    fadvise_paths=fadvise,
                                )
                                if (
                                    not is_twin
                                    and phase == "cold-build"
                                    and meas.get("exit_code") == 0
                                    and out_p.is_file()
                                ):
                                    if (
                                        block == 0
                                        and manifest_cells[cell.cell_id]["binary_sha256"] is None
                                    ):
                                        bmet = _binary_metrics(out_p, caps.strip_path, t_dir)
                                        manifest_cells[cell.cell_id].update(bmet)
                                    # Cache last successful cold-build binary per (cell_id, block) for runtime reuse.
                                    if (
                                        not args.skip_runtime
                                        and cell.profile.run_cmd
                                        and not any("{build_dir}" in tok for tok in cell.profile.run_cmd)
                                    ):
                                        cell_tag = hashlib.sha256(cell.cell_id.encode("utf-8")).hexdigest()[:16]
                                        dst_dir = block_bins_root / f"{cell_tag}_b{block}"
                                        dst_dir.mkdir(parents=True, exist_ok=True)
                                        cached_bin = dst_dir / "bench_bin"
                                        cached_bin.unlink(missing_ok=True)
                                        shutil.move(str(out_p), str(cached_bin))
                                        gpu_sidecar = Path(f"{out_p}.gpu")
                                        if gpu_sidecar.is_file():
                                            cached_gpu = Path(f"{cached_bin}.gpu")
                                            cached_gpu.unlink(missing_ok=True)
                                            shutil.move(str(gpu_sidecar), str(cached_gpu))
                                        cached_block_bins[(cell.cell_id, block)] = cached_bin
                                row = _make_trial_row(
                                    kind="aa_control" if is_twin else "compile",
                                    phase=phase,
                                    cell_id=cell.cell_id,
                                    task=task.id,
                                    lang=cell.lang.id,
                                    backend=cell.backend.id,
                                    profile=cell.profile.name,
                                    track=cell.impl.track,
                                    variant=cell.impl.variant,
                                    workload=workload.name,
                                    scale_n=None,
                                    block=block,
                                    round_idx=rnd,
                                    order_in_round=order_idx,
                                    env_pad_bytes=env_pad,
                                    is_aa_twin=is_twin,
                                    meas=meas,
                                    caps=caps,
                                )
                                write_row(row)
                            finally:
                                shutil.rmtree(t_dir, ignore_errors=True)

        # 2. Runtime execution (blocks x rounds randomized RCBD with per-block binaries).
        run_eligible = [c for c in cells if c.profile.kind in ("compile", "interp") and c.profile.run_cmd]
        if not run_eligible:
            return

        if not args.skip_runtime:
            for block in range(args.blocks):
                _wait_quiet_between_blocks(args)
                env_pad = rng.randint(0, args.env_pad_max) if args.env_pad_max > 0 else 0
                block_dir = campaign_tmp / f"rt_{task.id}_b{block}"
                block_dir.mkdir(parents=True, exist_ok=True)
                try:
                    prepared: list[tuple[RuntimeCell, list[str], dict[str, str], Path]] = []
                    for idx, cell in enumerate(run_eligible):
                        c_dir = block_dir / f"cell_{idx}"
                        src_d = c_dir / "src"
                        bld_d = c_dir / "build"
                        bld_d.mkdir(parents=True, exist_ok=True)
                        entry, srcs, cwd_d = _stage_impl_sources(cell.impl, src_d)
                        out_p = bld_d / "bench_bin"
                        extra_flags = _allowed_extra_flags(cell.impl)
                        run_env = _build_env(
                            cell.backend,
                            cell.profile,
                            build_dir=bld_d,
                            src_dir=cwd_d,
                            disp_bin=caps.disp_bin,
                        )

                        reused_bin = cached_block_bins.pop((cell.cell_id, block), None)
                        if cell.profile.kind == "compile":
                            if reused_bin is not None and reused_bin.is_file():
                                shutil.move(str(reused_bin), str(out_p))
                                reused_gpu = Path(f"{reused_bin}.gpu")
                                if reused_gpu.is_file():
                                    shutil.move(str(reused_gpu), f"{out_p}.gpu")
                                shutil.rmtree(reused_bin.parent, ignore_errors=True)
                            else:
                                b_cmd = _expand_build_cmd(
                                    cell.lang,
                                    cell.profile,
                                    src=entry,
                                    srcs=srcs,
                                    src_dir=cwd_d,
                                    out=out_p,
                                    build_dir=bld_d,
                                    disp_bin=caps.disp_bin,
                                    extra_flags=extra_flags,
                                    raw_disp_mode=cell.impl.raw_disp_mode,
                                )
                                err_log = c_dir / "build_err.txt"
                                b_meas = _invoke_measure(
                                    measure_bin,
                                    b_cmd,
                                    caps=caps,
                                    env=run_env,
                                    mem_max=args.mem_max,
                                    swap_max=args.swap_max,
                                    timeout_s=args.timeout,
                                    cwd=cwd_d,
                                    stderr_path=err_log,
                                    allow_pmu=False,
                                    capture_telemetry=False,
                                )
                                if b_meas.get("exit_code") != 0:
                                    tail = ""
                                    if err_log.is_file():
                                        lines = err_log.read_text(errors="replace").splitlines()
                                        tail = " | ".join(lines[-2:])
                                    print(
                                        f"[runner] WARN build failed for {cell.cell_id} (block {block}, rc={b_meas.get('exit_code')}): {tail}",
                                        file=sys.stderr,
                                    )
                                    if block == 0:
                                        manifest_cells[cell.cell_id]["verified"] = False
                                    continue
                            if block == 0 and out_p.is_file() and manifest_cells[cell.cell_id]["binary_sha256"] is None:
                                manifest_cells[cell.cell_id].update(_binary_metrics(out_p, caps.strip_path, c_dir))

                        r_cmd = _expand_run_cmd(
                            cell.profile,
                            src=entry,
                            srcs=srcs,
                            src_dir=cwd_d,
                            out=out_p,
                            build_dir=bld_d,
                            disp_bin=caps.disp_bin,
                            extra_flags=extra_flags,
                            task_args=task_args,
                        )

                        # Verify output once on block 0 (outside timed trials).
                        if block == 0:
                            chk_out = c_dir / "verify_stdout.bin"
                            v_meas = _invoke_measure(
                                measure_bin,
                                r_cmd,
                                caps=caps,
                                env=run_env,
                                mem_max=args.mem_max,
                                swap_max=args.swap_max,
                                timeout_s=args.timeout,
                                env_pad=env_pad,
                                stdin_path=stdin_path,
                                stdout_path=chk_out,
                                cwd=cwd_d,
                                allow_pmu=False,
                                capture_telemetry=False,
                            )
                            if chk_out.is_file():
                                chk_data = chk_out.read_bytes()
                                manifest_cells[cell.cell_id]["stdout_sha256"] = sha256_bytes(chk_data)
                                manifest_cells[cell.cell_id]["sample_output"] = _format_sample_output(chk_data)
                            if stdin_sha256 is not None:
                                manifest_cells[cell.cell_id]["stdin_sha256"] = stdin_sha256
                            ok = (v_meas.get("exit_code") == 0) and oracle.verify_runtime(
                                task, workload, stdin_path, chk_out
                            )
                            manifest_cells[cell.cell_id]["verified"] = ok
                            if not ok:
                                print(
                                    f"[runner] WARN verification mismatch/failure for {cell.cell_id} (rc={v_meas.get('exit_code')})",
                                    file=sys.stderr,
                                )
                            chk_out.unlink(missing_ok=True)

                        prepared.append((cell, r_cmd, run_env, cwd_d))

                    if not prepared:
                        continue

                    # Per-block warmups.
                    for _ in range(args.warmups):
                        for cell, r_cmd, run_env, cwd_d in prepared:
                            _invoke_measure(
                                measure_bin,
                                r_cmd,
                                caps=caps,
                                env=run_env,
                                mem_max=args.mem_max,
                                swap_max=args.swap_max,
                                timeout_s=args.timeout,
                                env_pad=env_pad,
                                stdin_path=stdin_path,
                                cwd=cwd_d,
                                allow_pmu=False,
                                allow_pin=not _has_parallel_badge(cell.impl),
                                capture_telemetry=False,
                            )

                    sched_base: list[tuple[tuple[RuntimeCell, list[str], dict[str, str], Path], bool]] = [
                        (item, False) for item in prepared
                    ]
                    if args.aa_control:
                        sched_base.append((prepared[0], True))

                    max_rounds = max(args.rounds, int(getattr(args, "max_rounds", 0) or 0))
                    target_ci_pct = float(getattr(args, "target_ci_pct", 0.0) or 0.0)
                    block_cell_ns: dict[str, list[int]] = {}
                    rnd = 0
                    while rnd < max_rounds:
                        pmu_grp = _pmu_group_for_round(caps, rnd)
                        perm = _fisher_yates(sched_base, rng)
                        for order_idx, ((cell, r_cmd, run_env, cwd_d), is_twin) in enumerate(perm):
                            lat_path: Path | None = None
                            trial_env = run_env
                            if task.allow_loopback_sockets and not is_twin:
                                lat_path = block_dir / f"lat_{rnd}_{order_idx}.json"
                                trial_env = dict(run_env)
                                trial_env["BENCH_LATENCY_OUT"] = str(lat_path)
                            meas = _invoke_measure(
                                measure_bin,
                                r_cmd,
                                caps=caps,
                                env=trial_env,
                                mem_max=args.mem_max,
                                swap_max=args.swap_max,
                                timeout_s=args.timeout,
                                env_pad=env_pad,
                                stdin_path=stdin_path,
                                cwd=cwd_d,
                                pmu_group=pmu_grp,
                                allow_pin=not _has_parallel_badge(cell.impl),
                            )
                            if not is_twin and meas.get("exit_code") == 0 and meas.get("wall_ns"):
                                block_cell_ns.setdefault(cell.cell_id, []).append(int(meas["wall_ns"]))
                            row = _make_trial_row(
                                kind="aa_control" if is_twin else "runtime",
                                phase="exec",
                                cell_id=cell.cell_id,
                                task=task.id,
                                lang=cell.lang.id,
                                backend=cell.backend.id,
                                profile=cell.profile.name,
                                track=cell.impl.track,
                                variant=cell.impl.variant,
                                workload=workload.name,
                                scale_n=None,
                                block=block,
                                round_idx=rnd,
                                order_in_round=order_idx,
                                env_pad_bytes=env_pad,
                                is_aa_twin=is_twin,
                                meas=meas,
                                caps=caps,
                            )
                            if lat_path is not None and lat_path.is_file():
                                try:
                                    lraw = json.loads(lat_path.read_text(encoding="utf-8"))
                                    if isinstance(lraw, dict):
                                        lclean = {
                                            k: float(lraw[k])
                                            for k in ("p50_us", "p95_us", "p99_us", "req_per_sec")
                                            if isinstance(lraw.get(k), (int, float))
                                        }
                                        if lclean:
                                            row["latency_stats"] = lclean
                                except Exception:
                                    pass
                                lat_path.unlink(missing_ok=True)
                            write_row(row)
                        rnd += 1
                        if rnd >= args.rounds and not _block_needs_more_rounds(block_cell_ns, target_ci_pct):
                            break
                finally:
                    shutil.rmtree(block_dir, ignore_errors=True)
    finally:
        shutil.rmtree(block_bins_root, ignore_errors=True)

    # 3. JIT steady-state warmup runs (for impl.jit_harness == True, profile declares run_jit_warmup_cmd, and --jit-iters > 0).
    if args.jit_iters > 0:
        jit_cells = [c for c in run_eligible if c.impl.jit_harness and c.profile.run_jit_warmup_cmd]
        invocations = max(2, args.blocks)
        for cell in jit_cells:
            for inv in range(invocations):
                j_dir = campaign_tmp / f"jit_{task.id}_{cell.lang.id}_{cell.backend.id}_{cell.profile.name}_{inv}"
                try:
                    src_d = j_dir / "src"
                    bld_d = j_dir / "build"
                    bld_d.mkdir(parents=True, exist_ok=True)
                    entry, srcs, cwd_d = _stage_impl_sources(cell.impl, src_d)
                    out_p = bld_d / "bench_bin"
                    extra_flags = _allowed_extra_flags(cell.impl)
                    jit_env = _build_env(
                        cell.backend,
                        cell.profile,
                        build_dir=bld_d,
                        src_dir=cwd_d,
                        disp_bin=caps.disp_bin,
                        extra={"BENCH_ITERS": str(args.jit_iters)},
                    )
                    if cell.profile.kind == "compile":
                        b_cmd = _expand_build_cmd(
                            cell.lang,
                            cell.profile,
                            src=entry,
                            srcs=srcs,
                            src_dir=cwd_d,
                            out=out_p,
                            build_dir=bld_d,
                            disp_bin=caps.disp_bin,
                            extra_flags=extra_flags,
                            raw_disp_mode=cell.impl.raw_disp_mode,
                        )
                        b_meas = _invoke_measure(
                            measure_bin,
                            b_cmd,
                            caps=caps,
                            env=jit_env,
                            mem_max=args.mem_max,
                            swap_max=args.swap_max,
                            timeout_s=args.timeout,
                            cwd=cwd_d,
                            allow_pmu=False,
                            capture_telemetry=False,
                        )
                        if b_meas.get("exit_code") != 0:
                            continue

                    jit_max_iters = max(args.jit_iters, int(getattr(args, "jit_max_iters", 0) or 0))
                    cur_iters = args.jit_iters
                    final_meas: dict[str, Any] = {}
                    final_iter_ns: list[int] = []
                    while True:
                        jit_env["BENCH_ITERS"] = str(cur_iters)
                        j_cmd = _expand_run_cmd(
                            cell.profile,
                            src=entry,
                            srcs=srcs,
                            src_dir=cwd_d,
                            out=out_p,
                            build_dir=bld_d,
                            disp_bin=caps.disp_bin,
                            extra_flags=extra_flags,
                            task_args=task_args,
                            jit_iters=cur_iters,
                        )
                        err_path = j_dir / f"jit_stderr_{cur_iters}.txt"
                        verify_jit = inv == 0 and manifest_cells[cell.cell_id].get("verified") is None
                        chk_out = (j_dir / "jit_stdout.bin") if verify_jit else None
                        env_pad = rng.randint(0, args.env_pad_max) if args.env_pad_max > 0 else 0
                        meas = _invoke_measure(
                            measure_bin,
                            j_cmd,
                            caps=caps,
                            env=jit_env,
                            mem_max=args.mem_max,
                            swap_max=args.swap_max,
                            timeout_s=args.timeout,
                            env_pad=env_pad,
                            stdin_path=stdin_path,
                            stdout_path=chk_out,
                            stderr_path=err_path,
                            cwd=cwd_d,
                        )
                        if verify_jit and chk_out is not None:
                            if chk_out.is_file():
                                chk_data = chk_out.read_bytes()
                                manifest_cells[cell.cell_id]["stdout_sha256"] = sha256_bytes(chk_data)
                                manifest_cells[cell.cell_id]["sample_output"] = _format_sample_output(chk_data)
                            ok = (meas.get("exit_code") == 0) and oracle.verify_runtime(
                                task, workload, stdin_path, chk_out
                            )
                            manifest_cells[cell.cell_id]["verified"] = ok
                            if not ok:
                                print(
                                    f"[runner] WARN JIT verification mismatch/failure for {cell.cell_id} (rc={meas.get('exit_code')})",
                                    file=sys.stderr,
                                )
                            chk_out.unlink(missing_ok=True)
                        iter_ns_vals = []
                        if err_path.is_file():
                            for ln in err_path.read_text(errors="replace").splitlines():
                                m = ITER_NS_RE.match(ln)
                                if m:
                                    iter_ns_vals.append(int(round(float(m.group(1)))))
                        final_meas = meas
                        final_iter_ns = iter_ns_vals
                        tail_cv = _jit_tail_cv_pct(iter_ns_vals)
                        if (
                            cur_iters >= jit_max_iters
                            or meas.get("exit_code") != 0
                            or (tail_cv is not None and tail_cv <= 3.0)
                        ):
                            break
                        cur_iters = min(jit_max_iters, cur_iters * 2)
                    meas = final_meas
                    iter_ns_vals = final_iter_ns
                    if not iter_ns_vals:
                        continue
                    for iter_idx, ns_val in enumerate(iter_ns_vals):
                        iter_meas = {
                            "wall_ns": ns_val,
                            "cpu_user_us": None,
                            "cpu_sys_us": None,
                            "peak_rss_kib": meas.get("peak_rss_kib"),
                            "cgroup_mem_peak_kib": meas.get("cgroup_mem_peak_kib"),
                            "min_flt": None,
                            "maj_flt": None,
                            "nvcsw": None,
                            "nivcsw": None,
                            "exit_code": meas.get("exit_code", 0),
                            "pmu": dict(EMPTY_PMU),
                            "cpu_freq_before_khz": meas.get("cpu_freq_before_khz"),
                            "cpu_freq_after_khz": meas.get("cpu_freq_after_khz"),
                            "cpu_temp_before_c": meas.get("cpu_temp_before_c"),
                            "cpu_temp_after_c": meas.get("cpu_temp_after_c"),
                            "thermal_throttle_delta": meas.get("thermal_throttle_delta"),
                            "host_steal_pct": meas.get("host_steal_pct"),
                        }
                        row = _make_trial_row(
                            kind="jit_iter",
                            phase="exec",
                            cell_id=cell.cell_id,
                            task=task.id,
                            lang=cell.lang.id,
                            backend=cell.backend.id,
                            profile=cell.profile.name,
                            track=cell.impl.track,
                            variant=cell.impl.variant,
                            workload=workload.name,
                            scale_n=None,
                            block=inv,
                            round_idx=iter_idx,
                            order_in_round=iter_idx,
                            env_pad_bytes=env_pad,
                            is_aa_twin=False,
                            meas=iter_meas,
                            caps=caps,
                        )
                        write_row(row)
                finally:
                    shutil.rmtree(j_dir, ignore_errors=True)


def _uses_global_cache(backend: BackendSpec, profile: ProfileSpec) -> bool:
    """True when a backend/profile populates {global_cache_dir} (e.g. Go GOCACHE, Zig stdlib cache)."""
    for v in backend.cache_env.values():
        if "{global_cache_dir}" in str(v):
            return True
    for cmd in (profile.build_cmd, profile.multi_build_cmd):
        if any("{global_cache_dir}" in str(tok) for tok in cmd):
            return True
    return False


def _run_scale_funcs_task(
    task: TaskSpec,
    cells: list[ScaleCell],
    *,
    args: argparse.Namespace,
    caps: HostCaps,
    measure_bin: Path,
    campaign_tmp: Path,
    rng: random.Random,
    oracle: OracleCache,
    raw_fh: Any,
    manifest_cells: dict[str, dict[str, Any]],
    compile_scenarios: list[str],
    scale_sizes: list[int],
    primed_global_caches: set[tuple[str, str, str]] | None = None,
) -> None:
    if args.skip_compile or not cells:
        return

    workload = _resolve_workload(task, args.workload)
    seed_arg = workload.arg.strip() or task.default_arg.strip() or "1"
    n_modules = args.scale_modules if args.scale_modules is not None else (workload.scale_m or 4)
    check_cells = [c for c in cells if c.profile.kind == "check" and c.profile.build_cmd]
    build_cells = [c for c in cells if c.profile.kind == "compile" and c.profile.build_cmd]

    # Prime shared stdlib/global caches (Go GOCACHE, Zig global cache) once untimed
    # per (lang, backend, profile) so the first measured scale_n never times stdlib builds.
    if primed_global_caches is None:
        primed_global_caches = set()
    for cell in build_cells + check_cells:
        pkey = (cell.lang.id, cell.backend.id, cell.profile.name)
        if pkey in primed_global_caches or not _uses_global_cache(cell.backend, cell.profile):
            continue
        emitter = cell.lang.emitter_for(task.id)
        if emitter is None:
            continue
        p_dir = campaign_tmp / f"prime_{cell.lang.id}_{cell.backend.id}_{cell.profile.name}_{task.id}"
        try:
            w_d = p_dir / "work"
            b_d = p_dir / "build"
            w_d.mkdir(parents=True, exist_ok=True)
            b_d.mkdir(parents=True, exist_ok=True)
            em_p = _emit_scale_sources(emitter, 4, min(2, n_modules), w_d, "none")
            p_entry = Path(em_p["entry"])
            p_srcs = [Path(s) for s in em_p["sources"]]
            p_out = b_d / "prime_bin"
            p_cmd = _expand_build_cmd(
                cell.lang,
                cell.profile,
                src=p_entry,
                srcs=p_srcs,
                src_dir=w_d,
                out=p_out,
                build_dir=b_d,
                disp_bin=caps.disp_bin,
                multi=True,
            )
            p_env = _build_env(
                cell.backend,
                cell.profile,
                incremental=False,
                build_dir=b_d,
                src_dir=w_d,
                disp_bin=caps.disp_bin,
            )
            p_res = _invoke_measure(
                measure_bin,
                p_cmd,
                caps=caps,
                env=p_env,
                mem_max=args.mem_max,
                swap_max=args.swap_max,
                timeout_s=args.timeout,
                cwd=w_d,
                allow_pmu=False,
                capture_telemetry=False,
            )
            if p_res.get("exit_code") == 0:
                primed_global_caches.add(pkey)
            else:
                print(
                    f"[runner] WARN global cache prime failed for {pkey} (rc={p_res.get('exit_code')})",
                    file=sys.stderr,
                )
        finally:
            shutil.rmtree(p_dir, ignore_errors=True)

    def write_row(row: dict[str, Any]) -> None:
        raw_fh.write(json.dumps(row, separators=(",", ":")) + "\n")
        raw_fh.flush()

    for cell in cells:
        manifest_cells.setdefault(
            cell.cell_id,
            {
                "source_file": _source_file_rel(cell.lang.emitter_for(task.id)) if cell.lang.emitter_for(task.id) else None,
                "source_sha256": None,
                "gz_bytes": None,
                "loc": None,
                "token_count": None,
                "binary_sha256": None,
                "binary_bytes": None,
                "stripped_bytes": None,
                "verified": None,
                "stdout_sha256": None,
                "stdin_sha256": None,
                "sample_output": None,
                "badges": [],
            },
        )

    cold_phases = [s for s in compile_scenarios if s in ("cold-build", "cold-disk", "check")]
    incr_phases = [
        s for s in ("incr-unchanged", "incr-leaf", "incr-shared", "bad-edit") if s in compile_scenarios
    ]

    # Interleave cold and incremental trials inside each (block, round) so shared-host
    # load/thermal drift affects cold and incremental builds symmetrically.
    unified_sched: list[tuple[str, int, ScaleCell, bool]] = []
    for phase in cold_phases:
        eligible = check_cells if phase == "check" else build_cells
        if not eligible:
            continue
        for sn in scale_sizes:
            for c in eligible:
                unified_sched.append((phase, sn, c, False))
        if args.aa_control:
            unified_sched.append((phase, scale_sizes[0], eligible[0], True))
    if incr_phases and build_cells:
        for sn in scale_sizes:
            for c in build_cells:
                unified_sched.append(("incr", sn, c, False))
        if args.aa_control:
            unified_sched.append(("incr", scale_sizes[0], build_cells[0], True))
    if not unified_sched:
        return

    c_rounds = args.compile_rounds or args.rounds
    for block in range(args.blocks):
        _wait_quiet_between_blocks(args)
        env_pad = rng.randint(0, args.env_pad_max) if args.env_pad_max > 0 else 0
        for rnd in range(c_rounds):
            pmu_grp = _pmu_group_for_round(caps, rnd)
            perm = _fisher_yates(unified_sched, rng)
            for order_idx, (mode, scale_n, cell, is_twin) in enumerate(perm):
                emitter = cell.lang.emitter_for(task.id)
                assert emitter is not None
                # Share the tree across phases, but never between sizes, trials or A/A twins.
                trial = f"{args.seed}:{task.id}:{scale_n}:{block}:{rnd}:{int(is_twin)}"
                stress_seed = int.from_bytes(hashlib.blake2s(trial.encode(), digest_size=4).digest(), "big") or 1
                if mode != "incr":
                    phase = mode
                    t_dir = campaign_tmp / f"sf_{task.id}_{phase}_n{scale_n}_b{block}_r{rnd}_o{order_idx}"
                    try:
                        work_dir = t_dir / "work"
                        bld_dir = t_dir / "build"
                        work_dir.mkdir(parents=True, exist_ok=True)
                        bld_dir.mkdir(parents=True, exist_ok=True)
                        em = _emit_scale_sources(
                            emitter, scale_n, n_modules, work_dir, "none", seed=stress_seed
                        )
                        entry = Path(em["entry"])
                        srcs = [Path(s) for s in em["sources"]]
                        out_p = bld_dir / "bench_bin"
                        cmd = _expand_build_cmd(
                            cell.lang,
                            cell.profile,
                            src=entry,
                            srcs=srcs,
                            src_dir=work_dir,
                            out=out_p,
                            build_dir=bld_dir,
                            disp_bin=caps.disp_bin,
                            multi=True,
                        )
                        env = _build_env(
                            cell.backend,
                            cell.profile,
                            incremental=False,
                            build_dir=bld_dir,
                            src_dir=work_dir,
                            disp_bin=caps.disp_bin,
                        )
                        fadvise = ([cell.toolchain_bin, *srcs] if phase == "cold-disk" else None)
                        meas = _invoke_measure(
                            measure_bin,
                            cmd,
                            caps=caps,
                            env=env,
                            mem_max=args.mem_max,
                            swap_max=args.swap_max,
                            timeout_s=args.timeout,
                            env_pad=env_pad,
                            cwd=work_dir,
                            fadvise_paths=fadvise,
                            pmu_group=pmu_grp,
                        )
                        if not is_twin and block == 0 and rnd == 0:
                            s_met = source_metrics(srcs)
                            sz_rec: dict[str, Any] = {
                                "source_sha256": sha256_files(srcs),
                                "gz_bytes": s_met["gz_bytes"],
                                "loc": int(em.get("loc") or s_met["loc"]),
                                "token_count": s_met["token_count"],
                            }
                            if phase == "cold-build" and meas.get("exit_code") == 0 and out_p.is_file():
                                sz_rec.update(_binary_metrics(out_p, caps.strip_path, t_dir))
                            manifest_cells[cell.cell_id].setdefault("by_scale_n", {})[str(scale_n)] = dict(
                                manifest_cells[cell.cell_id].get("by_scale_n", {}).get(str(scale_n), {}),
                                **sz_rec,
                            )
                            manifest_cells[cell.cell_id].update(sz_rec)
                            if phase == "cold-build" and meas.get("exit_code") == 0 and out_p.is_file():
                                if cell.profile.run_cmd:
                                    chk_out = t_dir / "chk_none.out"
                                    r_cmd = _expand_run_cmd(
                                        cell.profile,
                                        src=entry,
                                        srcs=srcs,
                                        src_dir=work_dir,
                                        out=out_p,
                                        build_dir=bld_dir,
                                        disp_bin=caps.disp_bin,
                                        task_args=[seed_arg],
                                    )
                                    rm = _invoke_measure(
                                        measure_bin,
                                        r_cmd,
                                        caps=caps,
                                        env=env,
                                        mem_max=args.mem_max,
                                        swap_max=args.swap_max,
                                        timeout_s=args.timeout,
                                        stdout_path=chk_out,
                                        cwd=work_dir,
                                        allow_pmu=False,
                                        capture_telemetry=False,
                                    )
                                    if chk_out.is_file():
                                        chk_data = chk_out.read_bytes()
                                        out_sha = sha256_bytes(chk_data)
                                        out_sample = _format_sample_output(chk_data)
                                        manifest_cells[cell.cell_id].setdefault("by_scale_n", {}).setdefault(
                                            str(scale_n), {}
                                        ).update(
                                            {
                                                "stdout_sha256": out_sha,
                                                "sample_output": out_sample,
                                            }
                                        )
                                        manifest_cells[cell.cell_id]["stdout_sha256"] = out_sha
                                        manifest_cells[cell.cell_id]["sample_output"] = out_sample
                                    ok = (rm.get("exit_code") == 0) and oracle.verify_scale(
                                        task, seed_arg, scale_n, "none", chk_out
                                    )
                                    prev = manifest_cells[cell.cell_id]["verified"]
                                    manifest_cells[cell.cell_id]["verified"] = (
                                        ok if prev is None else (prev and ok)
                                    )
                                    if not ok:
                                        print(
                                            f"[runner] WARN {task.id} cold verify failed for {cell.cell_id} N={scale_n}",
                                            file=sys.stderr,
                                        )
                        row = _make_trial_row(
                            kind="aa_control" if is_twin else "compile",
                            phase=phase,
                            cell_id=cell.cell_id,
                            task=task.id,
                            lang=cell.lang.id,
                            backend=cell.backend.id,
                            profile=cell.profile.name,
                            track=cell.track,
                            workload=workload.name,
                            scale_n=scale_n,
                            block=block,
                            round_idx=rnd,
                            order_in_round=order_idx,
                            env_pad_bytes=env_pad,
                            is_aa_twin=is_twin,
                            meas=meas,
                            caps=caps,
                        )
                        row["stress_seed"] = stress_seed
                        write_row(row)
                    finally:
                        shutil.rmtree(t_dir, ignore_errors=True)
                    continue

                # Incremental scenarios: prime once into {build_dir} with incr_cache_env, then
                # measure incr-unchanged, incr-leaf, incr-shared, bad-edit with clean base restoration.
                t_dir = campaign_tmp / f"sf_{task.id}_incr_n{scale_n}_b{block}_r{rnd}_o{order_idx}"
                try:
                    work_dir = t_dir / "work"
                    bld_dir = t_dir / "build"
                    work_dir.mkdir(parents=True, exist_ok=True)
                    bld_dir.mkdir(parents=True, exist_ok=True)

                    em0 = _emit_scale_sources(
                        emitter, scale_n, n_modules, work_dir, "none", seed=stress_seed
                    )
                    entry = Path(em0["entry"])
                    srcs = [Path(s) for s in em0["sources"]]
                    out_p = bld_dir / "bench_bin"
                    incr_env = _build_env(
                        cell.backend,
                        cell.profile,
                        incremental=True,
                        build_dir=bld_dir,
                        src_dir=work_dir,
                        disp_bin=caps.disp_bin,
                    )
                    incr_cmd = _expand_build_cmd(
                        cell.lang,
                        cell.profile,
                        src=entry,
                        srcs=srcs,
                        src_dir=work_dir,
                        out=out_p,
                        build_dir=bld_dir,
                        disp_bin=caps.disp_bin,
                        incremental=True,
                        multi=True,
                    )

                    # Prime build once into {build_dir}.
                    prime = _invoke_measure(
                        measure_bin,
                        incr_cmd,
                        caps=caps,
                        env=incr_env,
                        mem_max=args.mem_max,
                        swap_max=args.swap_max,
                        timeout_s=args.timeout,
                        env_pad=env_pad,
                        cwd=work_dir,
                        allow_pmu=False,
                        capture_telemetry=False,
                    )
                    if prime.get("exit_code") != 0:
                        print(
                            f"[runner] WARN {task.id} prime build failed for {cell.cell_id} N={scale_n} (rc={prime.get('exit_code')})",
                            file=sys.stderr,
                        )
                        continue

                    if not is_twin and block == 0 and rnd == 0 and str(scale_n) not in manifest_cells[cell.cell_id].get("by_scale_n", {}):
                        s_met = source_metrics(srcs)
                        sz_rec = {
                            "source_sha256": sha256_files(srcs),
                            "gz_bytes": s_met["gz_bytes"],
                            "loc": int(em0.get("loc") or s_met["loc"]),
                            "token_count": s_met["token_count"],
                        }
                        if out_p.is_file():
                            sz_rec.update(_binary_metrics(out_p, caps.strip_path, t_dir))
                        manifest_cells[cell.cell_id].setdefault("by_scale_n", {})[str(scale_n)] = sz_rec
                        if manifest_cells[cell.cell_id]["loc"] is None:
                            manifest_cells[cell.cell_id].update(sz_rec)

                    dirty_edit = "none"

                    def restore_clean_primed() -> bool:
                        nonlocal dirty_edit, entry, srcs, incr_cmd
                        if dirty_edit == "none":
                            return True
                        snap = _snapshot_file_state(srcs)
                        em_r = _emit_scale_sources(
                            emitter, scale_n, n_modules, work_dir, "none", seed=stress_seed
                        )
                        entry = Path(em_r["entry"])
                        srcs = [Path(s) for s in em_r["sources"]]
                        _ensure_modified_mtimes_advance(snap, srcs)
                        incr_cmd = _expand_build_cmd(
                            cell.lang,
                            cell.profile,
                            src=entry,
                            srcs=srcs,
                            src_dir=work_dir,
                            out=out_p,
                            build_dir=bld_dir,
                            disp_bin=caps.disp_bin,
                            incremental=True,
                            multi=True,
                        )
                        rb = _invoke_measure(
                            measure_bin,
                            incr_cmd,
                            caps=caps,
                            env=incr_env,
                            mem_max=args.mem_max,
                            swap_max=args.swap_max,
                            timeout_s=args.timeout,
                            env_pad=env_pad,
                            cwd=work_dir,
                            allow_pmu=False,
                            capture_telemetry=False,
                        )
                        dirty_edit = "none"
                        return rb.get("exit_code") == 0

                    for phase in incr_phases:
                        if phase == "incr-unchanged":
                            meas = _invoke_measure(
                                measure_bin,
                                incr_cmd,
                                caps=caps,
                                env=incr_env,
                                mem_max=args.mem_max,
                                swap_max=args.swap_max,
                                timeout_s=args.timeout,
                                env_pad=env_pad,
                                cwd=work_dir,
                            )
                        else:
                            edit_mode = {
                                "incr-leaf": "leaf",
                                "incr-shared": "shared",
                                "bad-edit": "bad",
                            }[phase]
                            if not restore_clean_primed():
                                continue
                            snap = _snapshot_file_state(srcs)
                            em_e = _emit_scale_sources(
                                emitter, scale_n, n_modules, work_dir, edit_mode, seed=stress_seed
                            )
                            entry = Path(em_e["entry"])
                            srcs = [Path(s) for s in em_e["sources"]]
                            _ensure_modified_mtimes_advance(snap, srcs)
                            incr_cmd = _expand_build_cmd(
                                cell.lang,
                                cell.profile,
                                src=entry,
                                srcs=srcs,
                                src_dir=work_dir,
                                out=out_p,
                                build_dir=bld_dir,
                                disp_bin=caps.disp_bin,
                                incremental=True,
                                multi=True,
                            )
                            meas = _invoke_measure(
                                measure_bin,
                                incr_cmd,
                                caps=caps,
                                env=incr_env,
                                mem_max=args.mem_max,
                                swap_max=args.swap_max,
                                timeout_s=args.timeout,
                                env_pad=env_pad,
                                cwd=work_dir,
                            )
                            dirty_edit = edit_mode

                            if phase in ("incr-leaf", "incr-shared") and meas.get("exit_code") == 0:
                                if cell.profile.run_cmd and out_p.is_file():
                                    chk_out = t_dir / f"chk_{edit_mode}.out"
                                    r_cmd = _expand_run_cmd(
                                        cell.profile,
                                        src=entry,
                                        srcs=srcs,
                                        src_dir=work_dir,
                                        out=out_p,
                                        build_dir=bld_dir,
                                        disp_bin=caps.disp_bin,
                                        task_args=[seed_arg],
                                    )
                                    rm = _invoke_measure(
                                        measure_bin,
                                        r_cmd,
                                        caps=caps,
                                        env=incr_env,
                                        mem_max=args.mem_max,
                                        swap_max=args.swap_max,
                                        timeout_s=args.timeout,
                                        stdout_path=chk_out,
                                        cwd=work_dir,
                                        allow_pmu=False,
                                        capture_telemetry=False,
                                    )
                                    ok = (rm.get("exit_code") == 0) and oracle.verify_scale(
                                        task, seed_arg, scale_n, edit_mode, chk_out
                                    )
                                    if not is_twin:
                                        prev = manifest_cells[cell.cell_id]["verified"]
                                        manifest_cells[cell.cell_id]["verified"] = (
                                            ok if prev is None else (prev and ok)
                                        )
                                    if not ok:
                                        print(
                                            f"[runner] WARN {phase} output mismatch for {cell.cell_id} N={scale_n}",
                                            file=sys.stderr,
                                        )
                            elif phase == "bad-edit":
                                if meas.get("exit_code") == 0:
                                    print(
                                        f"[runner] WARN bad-edit unexpectedly succeeded for {cell.cell_id} N={scale_n}",
                                        file=sys.stderr,
                                    )
                                    if not is_twin:
                                        manifest_cells[cell.cell_id]["verified"] = False

                        row = _make_trial_row(
                            kind="aa_control" if is_twin else "compile",
                            phase=phase,
                            cell_id=cell.cell_id,
                            task=task.id,
                            lang=cell.lang.id,
                            backend=cell.backend.id,
                            profile=cell.profile.name,
                            track=cell.track,
                            workload=workload.name,
                            scale_n=scale_n,
                            block=block,
                            round_idx=rnd,
                            order_in_round=order_idx,
                            env_pad_bytes=env_pad,
                            is_aa_twin=is_twin,
                            meas=meas,
                            caps=caps,
                        )
                        row["stress_seed"] = stress_seed
                        write_row(row)
                finally:
                    shutil.rmtree(t_dir, ignore_errors=True)


def build_arg_parser() -> argparse.ArgumentParser:
    ap = argparse.ArgumentParser(description=__doc__)
    ap.add_argument("--langs", action="append", help="Filter languages (comma-separated or repeated)")
    ap.add_argument("--backends", action="append", help="Filter backends (comma-separated or repeated)")
    ap.add_argument("--tasks", action="append", help="Filter tasks (comma-separated or repeated)")
    ap.add_argument(
        "--tracks",
        action="append",
        help="Filter tracks (default: strict-algo,idiomatic-safe,verified)",
    )
    ap.add_argument(
        "--profiles",
        action="append",
        help="Filter profiles (default: check,dev,opt,max,verified)",
    )
    ap.add_argument("--workload", choices=("smoke", "bench", "heavy"), default="smoke")
    ap.add_argument("--blocks", type=int, default=3, help="Outer randomization blocks (default: 3)")
    ap.add_argument("--rounds", type=int, default=5, help="Randomized rounds per block (default: 5)")
    ap.add_argument("--warmups", type=int, default=1, help="Unrecorded warmup runs per cell (default: 1)")
    ap.add_argument(
        "--env-pad-max",
        type=int,
        default=2048,
        help="Max Mytkowicz BENCH_PAD byte size per block (default: 2048)",
    )
    ap.add_argument("--seed", type=int, default=42, help="Deterministic RNG seed (default: 42)")
    ap.add_argument(
        "--compile-scenarios",
        help="Comma list from cold-build,cold-disk,incr-unchanged,incr-leaf,incr-shared,check,bad-edit",
    )
    ap.add_argument(
        "--scale-sizes",
        help="Comma ints for scale_funcs (default: 64,256 for smoke; 64,256,1024 for bench/heavy)",
    )
    ap.add_argument("--scale-modules", type=int, help="Override module count M for scale_funcs")
    ap.add_argument("--skip-compile", action="store_true", help="Skip compile-time scenario trials")
    ap.add_argument("--skip-runtime", action="store_true", help="Skip runtime execution trials")
    ap.add_argument(
        "--compile-rounds",
        type=int,
        default=None,
        help="RCBD rounds per block for compile/incremental scenarios (defaults to --rounds)",
    )
    ap.add_argument(
        "--jit-iters",
        type=int,
        default=0,
        help="In-process iteration count for JIT steady-state runs (0 disables)",
    )
    ap.add_argument(
        "--jit-max-iters",
        type=int,
        default=0,
        help="Auto-extend JIT iterations up to this cap when tail CV > 3%% (0 disables)",
    )
    ap.add_argument(
        "--target-ci-pct",
        type=float,
        default=0.0,
        help="Adaptive runtime round extension target 95%% half-width %% per block (0 disables)",
    )
    ap.add_argument(
        "--max-rounds",
        type=int,
        default=0,
        help="Maximum rounds per block when --target-ci-pct is enabled (0 uses --rounds)",
    )
    ap.add_argument(
        "--wait-quiet-s",
        type=float,
        default=0.0,
        help="Pause up to N seconds between blocks if host load1 spikes above --max-load",
    )
    ap.add_argument(
        "--pin-cpus",
        default=None,
        help='CPU list for taskset (default: "0" when taskset is available; "" disables)',
    )
    ap.add_argument("--mem-max", default="2G", help="systemd-run MemoryMax cap (default: 2G)")
    ap.add_argument("--swap-max", default="256M", help="systemd-run MemorySwapMax cap (default: 256M)")
    ap.add_argument("--timeout", type=float, default=120.0, help="Per-trial timeout in seconds (default: 120)")
    ap.add_argument(
        "--aa-control",
        action=argparse.BooleanOptionalAction,
        default=True,
        help="Embed A/A control twin inside randomized RCBD schedule (default: enabled)",
    )
    ap.add_argument("--machine-slug", help="Override detected machine slug")
    ap.add_argument("--campaign-id", help="Override generated campaign ID")
    ap.add_argument("--out-dir", type=Path, help="Override output shard directory")
    ap.add_argument("--max-load", type=float, default=4.0, help="Max allowed 1-min load average (default: 4.0)")
    ap.add_argument("--allow-noisy", action="store_true", help="Bypass host-load / strict-host refusals")
    ap.add_argument(
        "--strict-host",
        action="store_true",
        help="Require clean host (low load, taskset when pinning, non-powersave governor)",
    )
    ap.add_argument("--dry-run", action="store_true", help="Print planned cells and exit without running")
    ap.add_argument("--no-pmu", action="store_true", help="Disable Linux perf_event_open PMU counters")
    ap.add_argument(
        "--pmu-mode",
        choices=("split", "legacy6", "extended"),
        default="split",
        help="PMU scheduling mode: split alternates 4-PMC core4/aux4 groups for 100%% coverage (default: split)",
    )
    ap.add_argument(
        "--pmu-extended",
        action="store_true",
        help="Enable extended microarch PMU counters (ref_cycles, L1D/dTLB/iTLB misses; may multiplex)",
    )
    ap.add_argument(
        "--compress-raw",
        action="store_true",
        help="Write gzip-compressed raw.jsonl.gz instead of plain raw.jsonl",
    )
    ap.add_argument(
        "--skip-cached",
        action="store_true",
        help="Skip runtime cells whose verified (cell_id, source_sha256, toolchain_sha256, workload) already exist in prior shards while keeping GCC -O2 baseline paired per active task",
    )
    ap.add_argument(
        "--cache-dir",
        type=Path,
        default=None,
        help="Override prior-shard directory consulted by --skip-cached (defaults to runs/<machine_slug>)",
    )
    ap.add_argument(
        "--strict-harness-cache",
        action="store_true",
        help="With --skip-cached, also require matching harness_sha256",
    )
    ap.add_argument(
        "--pair-gcc",
        action="store_true",
        help="Always include c:gcc:opt:strict-algo as same-campaign paired baseline for every active runtime task",
    )
    return ap


def main(argv: list[str] | None = None) -> int:
    ap = build_arg_parser()
    args = ap.parse_args(argv)

    if args.blocks < 1 or args.rounds < 1 or args.warmups < 0 or args.env_pad_max < 0 or (args.compile_rounds is not None and args.compile_rounds < 1):
        ap.error("--blocks, --rounds, and --compile-rounds must be >= 1; --warmups and --env-pad-max must be >= 0")

    langs_filter = _split_list_arg(args.langs)
    backends_filter = _split_list_arg(args.backends)
    tasks_filter = _split_list_arg(args.tasks)
    tracks_filter = _split_list_arg(args.tracks) or ["strict-algo", "idiomatic-safe", "verified"]
    profiles_filter = _split_list_arg(args.profiles) or ["check", "dev", "opt", "max", "verified"]

    bad_tracks = [t for t in tracks_filter if t not in VALID_TRACKS]
    if bad_tracks:
        ap.error(f"unknown track(s): {', '.join(bad_tracks)}")
    bad_profiles = [p for p in profiles_filter if p not in VALID_PROFILES]
    if bad_profiles:
        ap.error(f"unknown profile(s): {', '.join(bad_profiles)}")

    explicit_scenarios: list[str] | None = None
    if args.compile_scenarios:
        explicit_scenarios = _split_list_arg([args.compile_scenarios]) or []
        bad_scen = [s for s in explicit_scenarios if s not in ALL_COMPILE_SCENARIOS]
        if bad_scen:
            ap.error(f"unknown compile scenario(s): {', '.join(bad_scen)}")

    if args.scale_sizes:
        try:
            scale_sizes = sorted({int(x.strip()) for x in args.scale_sizes.split(",") if x.strip()})
        except ValueError:
            ap.error("--scale-sizes must be comma-separated integers")
        if not scale_sizes or any(n <= 0 for n in scale_sizes):
            ap.error("--scale-sizes entries must be positive integers")
    else:
        scale_sizes = [64, 256] if args.workload == "smoke" else [64, 256, 1024]

    # 1. Preflight host check (including honest PMU probe using compiled measure helper).
    machine = detect_machine_info(slug_override=args.machine_slug)
    load1 = _read_load1()
    temp_sensor = _discover_temp_sensor()
    temp_c = _read_temp_c(temp_sensor)
    taskset_path = shutil.which("taskset")
    if args.pin_cpus is None:
        pin_cpus = "0" if taskset_path else ""
    else:
        pin_cpus = args.pin_cpus.strip()
    pin0_cpu = _first_pin_cpu(pin_cpus)
    freq_sensor = _discover_freq_sensor(pin0_cpu)
    throttle_sensor = _discover_throttle_sensor(pin0_cpu)

    use_systemd, systemd_no_expand = _probe_systemd(args.mem_max, args.swap_max)
    caps = HostCaps(
        machine=machine,
        load1=load1,
        temp_sensor=temp_sensor,
        temp_c=temp_c,
        freq_sensor=freq_sensor,
        throttle_sensor=throttle_sensor,
        taskset_path=taskset_path,
        pin_cpus=pin_cpus,
        pin0_cpu=pin0_cpu,
        use_systemd=use_systemd,
        systemd_no_expand=systemd_no_expand,
        use_pmu=False,
        use_pmu_extended=bool((args.pmu_extended or args.pmu_mode == "extended") and not args.no_pmu),
        pmu_mode="extended" if args.pmu_extended else args.pmu_mode,
        strip_path=shutil.which("strip"),
        disp_bin=resolve_disp_binary() if (langs_filter is None or "disp" in langs_filter) else None,
    )

    with tempfile.TemporaryDirectory(prefix="disp-bench-suite-") as tmp_str:
        campaign_tmp = Path(tmp_str)
        measure_bin: Path | None = None
        if args.no_pmu:
            caps.use_pmu = False
            machine["pmu_hw_ok"] = False
            machine["pmu_reason"] = "disabled"
        else:
            try:
                measure_bin = _compile_measure_helper(campaign_tmp)
            except Exception as exc:
                if args.dry_run:
                    caps.use_pmu = False
                    machine["pmu_hw_ok"] = False
                    machine["pmu_reason"] = f"measure_compile_failed:{exc}"
                else:
                    raise
            else:
                pmu_hw_ok, pmu_reason = _probe_pmu(
                    measure_bin,
                    caps=caps,
                    mem_max=args.mem_max,
                    swap_max=args.swap_max,
                    no_pmu=args.no_pmu,
                )
                caps.use_pmu = pmu_hw_ok
                machine["pmu_hw_ok"] = pmu_hw_ok
                machine["pmu_reason"] = pmu_reason

        print(
            f"[runner] host={machine['slug']} ({machine['arch']}, {machine['cpu_model']}, "
            f"{machine['physical_cores']}c/{machine['logical_cpus']}t) "
            f"load1={load1} governor={machine['governor']} turbo={machine['turbo_enabled']} "
            f"temp_c={temp_c} pin_cpus={pin_cpus or 'off'} "
            f"systemd_cap={use_systemd} pmu_hw_ok={machine['pmu_hw_ok']} "
            f"pmu_reason={machine['pmu_reason']}"
            + (" pmu_extended=True" if caps.use_pmu and caps.use_pmu_extended else ""),
            file=sys.stderr,
        )

        if not args.dry_run and not args.allow_noisy:
            if load1 is not None and load1 > args.max_load:
                print(
                    f"[runner] ERROR: host 1-min load average {load1} exceeds --max-load {args.max_load} "
                    f"(pass --allow-noisy to override)",
                    file=sys.stderr,
                )
                return 2
            if args.strict_host:
                if load1 is not None and load1 > min(args.max_load, 1.5):
                    print(
                        f"[runner] ERROR: --strict-host load1={load1} > 1.5 (pass --allow-noisy to override)",
                        file=sys.stderr,
                    )
                    return 2
                if pin_cpus and not taskset_path:
                    print("[runner] ERROR: --strict-host requires taskset for CPU pinning", file=sys.stderr)
                    return 2
                if machine.get("governor") == "powersave":
                    print(
                        "[runner] ERROR: --strict-host refused CPU governor 'powersave' "
                        "(pass --allow-noisy to override)",
                        file=sys.stderr,
                    )
                    return 2

        # 2. Discover languages, tasks, toolchains, and runnable cells.
        all_langs = load_all_langs()
        all_tasks = load_all_tasks()

        selected_langs = {
            k: v for k, v in all_langs.items() if (langs_filter is None or k in langs_filter)
        }
        selected_tasks = {
            k: v for k, v in all_tasks.items() if (tasks_filter is None or k in tasks_filter)
        }

        toolchains_manifest: dict[str, dict[str, Any]] = {}
        probed_backends: dict[tuple[str, str], tuple[LangSpec, BackendSpec, Path]] = {}

        for lang in selected_langs.values():
            for backend in lang.backends.values():
                if backends_filter is not None and backend.id not in backends_filter:
                    continue
                info = probe_backend(lang, backend, arch=machine["arch"])
                if info is None:
                    continue
                tc_key = f"{lang.id}:{backend.id}"
                toolchains_manifest[tc_key] = {
                    "version": info["version"],
                    "binary_path": info["binary_path"],
                    "binary_sha256": info["binary_sha256"],
                    "nix_store_path": info["nix_store_path"],
                }
                probed_backends[(lang.id, backend.id)] = (lang, backend, Path(info["binary_path"]))

        runtime_impls = discover_impls(
            langs=list(selected_langs.keys()) if selected_langs else None,
            tasks=list(selected_tasks.keys()) if selected_tasks else None,
            tracks=tracks_filter,
        )

        runtime_cells_by_task: dict[str, list[RuntimeCell]] = {}
        for impl in runtime_impls:
            task = selected_tasks.get(impl.task)
            if task is None or task.kind != "runtime":
                continue
            lang = selected_langs.get(impl.lang)
            if lang is None:
                continue
            for backend in lang.backends.values():
                if not backend_matches_impl(backend, impl):
                    continue
                key = (lang.id, backend.id)
                if key not in probed_backends:
                    continue
                _, _, tc_bin = probed_backends[key]
                for prof_name in profiles_filter:
                    if impl.profiles and prof_name not in impl.profiles:
                        continue
                    prof = backend.profiles.get(prof_name)
                    if prof is None:
                        continue
                    if prof.requires_verified_source and not impl.is_verified_source:
                        continue
                    cid = make_cell_id(task.id, lang.id, backend.id, prof.name, impl.track, impl.variant)
                    runtime_cells_by_task.setdefault(task.id, []).append(
                        RuntimeCell(
                            cell_id=cid,
                            task=task,
                            lang=lang,
                            backend=backend,
                            profile=prof,
                            impl=impl,
                            toolchain_bin=tc_bin,
                        )
                    )

        if args.pair_gcc and runtime_cells_by_task:
            c_lang = all_langs.get("c")
            gcc_bkd = c_lang.backends.get("gcc") if c_lang else None
            gcc_opt = gcc_bkd.profiles.get("opt") if gcc_bkd else None
            if c_lang and gcc_bkd and gcc_opt:
                if ("c", "gcc") not in probed_backends:
                    ginfo = probe_backend(c_lang, gcc_bkd, arch=machine["arch"])
                    if ginfo is not None:
                        toolchains_manifest["c:gcc"] = {
                            "version": ginfo["version"],
                            "binary_path": ginfo["binary_path"],
                            "binary_sha256": ginfo["binary_sha256"],
                            "nix_store_path": ginfo["nix_store_path"],
                        }
                        probed_backends[("c", "gcc")] = (c_lang, gcc_bkd, Path(ginfo["binary_path"]))
                if ("c", "gcc") in probed_backends:
                    _, _, gcc_bin = probed_backends[("c", "gcc")]
                    c_impls = {
                        im.task: im
                        for im in discover_impls(
                            langs=["c"],
                            tasks=list(runtime_cells_by_task.keys()),
                            tracks=["strict-algo"],
                        )
                    }
                    for tid, cells in runtime_cells_by_task.items():
                        base_cid = make_cell_id(tid, "c", "gcc", "opt", "strict-algo")
                        if all(c.cell_id != base_cid for c in cells) and tid in c_impls:
                            cells.insert(
                                0,
                                RuntimeCell(
                                    cell_id=base_cid,
                                    task=all_tasks[tid],
                                    lang=c_lang,
                                    backend=gcc_bkd,
                                    profile=gcc_opt,
                                    impl=c_impls[tid],
                                    toolchain_bin=gcc_bin,
                                ),
                            )

        cached_skipped: list[str] = []
        if args.skip_cached and runtime_cells_by_task:
            cache_dir = (args.cache_dir or (RUNS_DIR / machine["slug"])).resolve()
            h_sha = _compute_harness_sha256() if args.strict_harness_cache else None
            cached_keys = _load_verified_cache(cache_dir, workload=args.workload, harness_sha256=h_sha)
            filtered_rt: dict[str, list[RuntimeCell]] = {}
            for tid, cells in runtime_cells_by_task.items():
                base_cid = make_cell_id(tid, "c", "gcc", "opt", "strict-algo")
                uncached: list[RuntimeCell] = []
                skipped_here: list[str] = []
                base_cell: RuntimeCell | None = None
                for c in cells:
                    if c.cell_id == base_cid:
                        base_cell = c
                    tc_sha = str((toolchains_manifest.get(f"{c.lang.id}:{c.backend.id}") or {}).get("binary_sha256") or "")
                    ckey = (c.cell_id, sha256_files(c.impl.sources), tc_sha)
                    if ckey in cached_keys:
                        skipped_here.append(c.cell_id)
                    else:
                        uncached.append(c)
                if not uncached:
                    cached_skipped.extend(skipped_here)
                    continue
                # Preserve mandatory same-campaign GCC -O2 baseline whenever any cell runs for this task.
                kept = list(uncached)
                if base_cell is not None and all(c.cell_id != base_cid for c in kept):
                    kept.insert(0, base_cell)
                    skipped_here = [cid for cid in skipped_here if cid != base_cid]
                cached_skipped.extend(skipped_here)
                filtered_rt[tid] = kept
            runtime_cells_by_task = filtered_rt
            if cached_skipped:
                print(
                    f"[runner] --skip-cached skipped {len(cached_skipped)} unchanged verified cell(s) from {cache_dir}",
                    file=sys.stderr,
                )

        scale_cells_by_task: dict[str, list[ScaleCell]] = {}
        scale_track = "strict-algo" if "strict-algo" in tracks_filter else tracks_filter[0]
        for task in selected_tasks.values():
            if task.kind != "compile-stress":
                continue
            for (lang_id, backend_id), (lang, backend, tc_bin) in sorted(probed_backends.items()):
                if backend.opt_in and not (backends_filter and backend_id in backends_filter):
                    continue
                if lang.emitter_for(task.id) is None:
                    continue
                for prof_name in profiles_filter:
                    prof = backend.profiles.get(prof_name)
                    if prof is None:
                        continue
                    if prof.requires_verified_source and scale_track != "verified":
                        continue
                    if prof.kind not in ("check", "compile"):
                        continue
                    cid = make_cell_id(task.id, lang_id, backend_id, prof.name, scale_track)
                    scale_cells_by_task.setdefault(task.id, []).append(
                        ScaleCell(
                            cell_id=cid,
                            task=task,
                            lang=lang,
                            backend=backend,
                            profile=prof,
                            track=scale_track,
                            toolchain_bin=tc_bin,
                        )
                    )

        rt_scenarios = (
            list(explicit_scenarios)
            if explicit_scenarios is not None
            else list(DEFAULT_RUNTIME_COMPILE_SCENARIOS)
        )
        sf_scenarios = (
            list(explicit_scenarios)
            if explicit_scenarios is not None
            else list(DEFAULT_SCALE_COMPILE_SCENARIOS)
        )

        if args.dry_run:
            plan = {
                "machine": machine,
                "workload": args.workload,
                "blocks": args.blocks,
                "rounds": args.rounds,
                "warmups": args.warmups,
                "env_pad_max": args.env_pad_max,
                "seed": args.seed,
                "aa_control": args.aa_control,
                "jit_iters": args.jit_iters,
                "pin_cpus": pin_cpus,
                "systemd_cap": use_systemd,
                "pmu_extended": caps.use_pmu_extended,
                "compress_raw": args.compress_raw,
                "toolchains": sorted(toolchains_manifest.keys()),
                "runtime_compile_scenarios": [] if args.skip_compile else [
                    s for s in rt_scenarios if s in ("cold-build", "cold-disk", "check")
                ],
                "scale_compile_scenarios": [] if args.skip_compile else sf_scenarios,
                "scale_sizes": scale_sizes,
                "runtime_cells": {
                    tid: [c.cell_id for c in cs] for tid, cs in sorted(runtime_cells_by_task.items())
                },
                "scale_cells": {
                    tid: [c.cell_id for c in cs] for tid, cs in sorted(scale_cells_by_task.items())
                },
                **({"cached_skipped": sorted(cached_skipped)} if args.skip_cached else {}),
            }
            print(json.dumps(plan, indent=2))
            return 0

        now_utc = datetime.now(timezone.utc)
        git_rev = _git_rev()
        git_short = git_rev[:8] if git_rev != "unknown" else "nogit"
        campaign_id = args.campaign_id or f"{now_utc.strftime('%Y%m%dT%H%M%SZ')}-{args.workload}-{git_short}"
        out_dir = (args.out_dir or (RUNS_DIR / machine["slug"] / campaign_id)).resolve()
        out_dir.mkdir(parents=True, exist_ok=True)
        raw_path = out_dir / ("raw.jsonl.gz" if args.compress_raw else "raw.jsonl")
        alt_raw_path = out_dir / ("raw.jsonl" if args.compress_raw else "raw.jsonl.gz")
        alt_raw_path.unlink(missing_ok=True)
        manifest_path = out_dir / "manifest.json"

        rng = random.Random(args.seed)
        oracle = OracleCache()
        stdin_cache = StdinCache(campaign_tmp)
        manifest_cells: dict[str, dict[str, Any]] = {}
        primed_global_caches: set[tuple[str, str, str]] = set()

        prev_global_cache = os.environ.get("BENCH_GLOBAL_CACHE_DIR")
        if not prev_global_cache:
            gcache = campaign_tmp / "global-cache"
            gcache.mkdir(parents=True, exist_ok=True)
            os.environ["BENCH_GLOBAL_CACHE_DIR"] = str(gcache)
        try:
            if measure_bin is None:
                measure_bin = _compile_measure_helper(campaign_tmp)

            raw_ctx = (
                gzip.open(raw_path, "wt", encoding="utf-8", compresslevel=6)
                if args.compress_raw
                else raw_path.open("w", encoding="utf-8")
            )
            with raw_ctx as raw_fh:
                for task_id in sorted(selected_tasks.keys()):
                    task = selected_tasks[task_id]
                    if task.kind == "runtime":
                        cells = runtime_cells_by_task.get(task_id, [])
                        if not cells:
                            continue
                        print(
                            f"[runner] task={task.id} (runtime) cells={len(cells)} blocks={args.blocks} rounds={args.rounds}",
                            file=sys.stderr,
                        )
                        _run_runtime_task(
                            task,
                            cells,
                            args=args,
                            caps=caps,
                            measure_bin=measure_bin,
                            campaign_tmp=campaign_tmp,
                            rng=rng,
                            oracle=oracle,
                            raw_fh=raw_fh,
                            manifest_cells=manifest_cells,
                            compile_scenarios=rt_scenarios,
                            stdin_cache=stdin_cache,
                            primed_global_caches=primed_global_caches,
                        )
                    elif task.kind == "compile-stress":
                        s_cells = scale_cells_by_task.get(task_id, [])
                        if not s_cells:
                            continue
                        print(
                            f"[runner] task={task.id} (compile-stress) cells={len(s_cells)} sizes={scale_sizes}",
                            file=sys.stderr,
                        )
                        _run_scale_funcs_task(
                            task,
                            s_cells,
                            args=args,
                            caps=caps,
                            measure_bin=measure_bin,
                            campaign_tmp=campaign_tmp,
                            rng=rng,
                            oracle=oracle,
                            raw_fh=raw_fh,
                            manifest_cells=manifest_cells,
                            compile_scenarios=sf_scenarios,
                            scale_sizes=scale_sizes,
                            primed_global_caches=primed_global_caches,
                        )
        finally:
            if prev_global_cache is None:
                os.environ.pop("BENCH_GLOBAL_CACHE_DIR", None)
            else:
                os.environ["BENCH_GLOBAL_CACHE_DIR"] = prev_global_cache

    active_scenarios: list[str] = []
    if not args.skip_compile:
        if runtime_cells_by_task:
            for s in rt_scenarios:
                if s in ("cold-build", "cold-disk", "check") and s not in active_scenarios:
                    active_scenarios.append(s)
        if scale_cells_by_task:
            for s in sf_scenarios:
                if s not in active_scenarios:
                    active_scenarios.append(s)

    disk_cold = "cold-disk" in active_scenarios
    manifest: dict[str, Any] = {
        "schema_version": 1,
        "campaign_id": campaign_id,
        "recorded_at": now_utc.strftime("%Y-%m-%dT%H:%M:%SZ"),
        "git_rev": git_rev,
        "harness_sha256": _compute_harness_sha256(),
        "seed": args.seed,
        "machine": machine,
        "config": {
            "blocks": args.blocks,
            "rounds_per_block": args.rounds,
            "compile_rounds": args.compile_rounds or args.rounds,
            "warmups": args.warmups,
            "workload_profile": args.workload,
            "pin_cpus": pin_cpus or None,
            "env_pad_max": args.env_pad_max,
            "disk_cold": disk_cold,
            "mem_max": args.mem_max,
            "swap_max": args.swap_max,
            "timeout_s": args.timeout,
            "aa_control": args.aa_control,
            "jit_iters": args.jit_iters,
            "jit_max_iters": args.jit_max_iters,
            "target_ci_pct": args.target_ci_pct,
            "max_rounds": max(args.rounds, args.max_rounds),
            "wait_quiet_s": args.wait_quiet_s,
            "pmu_mode": caps.pmu_mode,
            "pmu_extended": caps.use_pmu_extended,
            "compress_raw": args.compress_raw,
            "compile_scenarios": active_scenarios,
            "scale_sizes": scale_sizes,
        },
        "toolchains": toolchains_manifest,
        "cells": manifest_cells,
    }
    manifest_path.write_text(json.dumps(manifest, indent=2) + "\n", encoding="utf-8")

    try:
        from stats import summarize_campaign  # type: ignore[import-not-found]

        summarize_campaign(out_dir)
    except ImportError:
        pass
    except Exception as exc:
        print(f"[runner] WARN summarize_campaign failed: {exc}", file=sys.stderr)

    print(str(out_dir))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
