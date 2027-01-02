"""Shared schema definitions, manifest loaders, and host/toolchain discovery."""

from __future__ import annotations

from dataclasses import dataclass, field
import gzip
import hashlib
import os
from pathlib import Path
import platform
import re
import shutil
import signal
import subprocess
import tomllib
from typing import Any

SUITE_ROOT = Path(__file__).resolve().parents[1]
REPO_ROOT = SUITE_ROOT.parents[1]
LANGS_DIR = SUITE_ROOT / "langs"
TASKS_DIR = SUITE_ROOT / "tasks"
IMPLS_DIR = SUITE_ROOT / "impls"
RUNS_DIR = SUITE_ROOT / "runs"

VALID_PROFILES = ("check", "dev", "opt", "max", "verified", "unsafe")
VALID_TRACKS = ("strict-algo", "idiomatic-safe", "verified", "tuned")
VARIANT_RE = re.compile(r"^[a-z0-9][a-z0-9._-]*$")


@dataclass
class LangAssurance:
    memory_model: str = "manual-ub"        # manual-ub | manual-checked | gc | ownership-affine | verified-kernel
    type_soundness: str = "weak-static"    # dynamic | weak-static | sound-static | dependent-verified
    null_safety: str = "nullable-ub"       # nullable-ub | nullable-runtime | option-typed
    int_overflow: str = "signed-ub"        # signed-ub | wrapping | checked-trap | arbitrary-precision
    race_freedom: str = "unchecked"        # unchecked | gc-safe-races | static-send-sync | pure-or-verified


@dataclass
class BackendAssurance:
    compiler_verified: str = "mature-audited"  # mechanized | small-kernel | mature-audited | experimental-or-jit
    tcb_loc: int = 1_000_000
    speculative_jit: bool = False
    known_miscompile_class: str = "low"        # verified | minimal | low | moderate | elevated


@dataclass
class ProfileSpec:
    name: str
    kind: str  # "check" | "compile" | "interp"
    build_cmd: list[str] = field(default_factory=list)
    multi_build_cmd: list[str] = field(default_factory=list)
    incr_build_cmd: list[str] = field(default_factory=list)
    sanitizer_build_cmd: list[str] = field(default_factory=list)
    run_cmd: list[str] = field(default_factory=list)
    run_jit_warmup_cmd: list[str] = field(default_factory=list)
    env: dict[str, str] = field(default_factory=dict)
    unsafe: bool = False
    requires_verified_source: bool = False
    ub_checks_enabled: str = "partial"  # none | partial | full
    aggressive_opt: bool = False


@dataclass
class BackendSpec:
    id: str
    label: str
    binary: str
    arches: list[str] = field(default_factory=lambda: ["x86_64", "aarch64"])
    version_cmd: list[str] = field(default_factory=list)
    cache_env: dict[str, str] = field(default_factory=dict)
    incr_cache_env: dict[str, str] = field(default_factory=dict)
    profiles: dict[str, ProfileSpec] = field(default_factory=dict)
    assurance: BackendAssurance = field(default_factory=BackendAssurance)
    opt_in: bool = False
    requires_gpu: bool = False


@dataclass
class PolicySpec:
    strict_algo_ban: list[str] = field(default_factory=list)
    idiomatic_safe_ban: list[str] = field(default_factory=list)
    allowed_shared_libs_strict: list[str] = field(default_factory=list)
    allowed_shared_libs_idiomatic: list[str] = field(default_factory=list)


@dataclass
class LangSpec:
    id: str
    label: str
    family: str
    safety_tier: int
    runtime_kind: str
    source_extensions: list[str]
    nix_shell: str
    root_dir: Path
    stress_emitter: Path | None
    policy: PolicySpec
    backends: dict[str, BackendSpec]
    stress_emitters: dict[str, Path] = field(default_factory=dict)
    assurance: LangAssurance = field(default_factory=LangAssurance)

    def emitter_for(self, task_id: str) -> Path | None:
        p = self.stress_emitters.get(task_id)
        if p is not None and p.exists():
            return p
        if task_id == "scale_funcs" and self.stress_emitter is not None and self.stress_emitter.exists():
            return self.stress_emitter
        return None


@dataclass
class WorkloadSpec:
    name: str
    arg: str = ""
    stdin_file: str | None = None
    stdin_generator: str | None = None
    stdin_arg: str | None = None
    stdin_sha256: str | None = None
    expected_sha256: str | None = None
    scale_n: int | None = None
    scale_m: int | None = None


@dataclass
class TaskSpec:
    id: str
    name: str
    category: str
    kind: str  # "runtime" | "compile-stress"
    compare_mode: str  # "exact" | "float_lines"
    default_arg: str
    root_dir: Path
    oracle_path: Path
    spec_path: Path
    workloads: dict[str, WorkloadSpec]
    stdin_generator: str | None = None
    scaling_args: list[str] = field(default_factory=list)
    min_output_distinct: int = 2
    float_rtol: float = 1e-9
    optional: bool = False
    allow_loopback_sockets: bool = False
    domain: str | None = None


@dataclass(frozen=True)
class NegativeMutation:
    file: str
    find: str
    replace: str
    profile: str = "verified"
    timeout_s: int = 120


@dataclass
class ImplSpec:
    lang: str
    task: str
    track: str
    root_dir: Path
    entry: Path
    sources: list[Path]
    variant: str = ""
    badges: list[str] = field(default_factory=list)
    extra_flags: list[str] = field(default_factory=list)
    backends: list[str] = field(default_factory=list)
    profiles: list[str] = field(default_factory=list)
    jit_harness: bool = False
    is_verified_source: bool = False
    raw_disp_mode: bool = True
    negative_mutation: NegativeMutation | None = None


def sha256_bytes(data: bytes) -> str:
    return hashlib.sha256(data).hexdigest()


def sha256_file(path: Path) -> str:
    return sha256_bytes(path.read_bytes())


def sha256_files(paths: list[Path]) -> str:
    h = hashlib.sha256()
    for p in sorted(paths):
        h.update(p.name.encode("utf-8"))
        h.update(b"\0")
        h.update(p.read_bytes())
        h.update(b"\0")
    return h.hexdigest()


def gzip_bytes_multi(paths: list[Path]) -> int:
    blob = b"\n".join(p.read_bytes() for p in sorted(paths))
    return len(gzip.compress(blob, compresslevel=9, mtime=0))


def source_metrics(paths: list[Path]) -> dict[str, int]:
    text = "\n".join(p.read_text(errors="replace") for p in sorted(paths))
    non_empty = [ln for ln in text.splitlines() if ln.strip()]
    tokens = re.findall(r"[A-Za-z_][A-Za-z0-9_]*|[0-9]+(?:\.[0-9]+)?|[^\sA-Za-z0-9_]", text)
    return {
        "gz_bytes": gzip_bytes_multi(paths),
        "loc": len(non_empty),
        "token_count": len(tokens),
        "raw_bytes": sum(p.stat().st_size for p in paths),
    }


def make_cell_id(task: str, lang: str, backend: str, profile: str, track: str, variant: str = "") -> str:
    if variant:
        return f"{task}:{lang}:{backend}:{profile}:{track}:{variant}"
    return f"{task}:{lang}:{backend}:{profile}:{track}"


def load_lang(lang_dir: Path) -> LangSpec:
    data = tomllib.loads((lang_dir / "lang.toml").read_text())
    pol_raw = data.get("policy", {})
    policy = PolicySpec(
        strict_algo_ban=list(pol_raw.get("strict_algo_ban", [])),
        idiomatic_safe_ban=list(pol_raw.get("idiomatic_safe_ban", [])),
        allowed_shared_libs_strict=list(pol_raw.get("allowed_shared_libs_strict", [])),
        allowed_shared_libs_idiomatic=list(pol_raw.get("allowed_shared_libs_idiomatic", [])),
    )
    lang_assur_raw = data.get("assurance") or {}
    lang_assurance = LangAssurance(
        memory_model=str(lang_assur_raw.get("memory_model", "manual-ub")),
        type_soundness=str(lang_assur_raw.get("type_soundness", "weak-static")),
        null_safety=str(lang_assur_raw.get("null_safety", "nullable-ub")),
        int_overflow=str(lang_assur_raw.get("int_overflow", "signed-ub")),
        race_freedom=str(lang_assur_raw.get("race_freedom", "unchecked")),
    )
    backends: dict[str, BackendSpec] = {}
    for b_id, b_raw in data.get("backends", {}).items():
        b_assur_raw = b_raw.get("assurance") or {}
        b_assurance = BackendAssurance(
            compiler_verified=str(b_assur_raw.get("compiler_verified", "mature-audited")),
            tcb_loc=int(b_assur_raw.get("tcb_loc", 1_000_000)),
            speculative_jit=bool(b_assur_raw.get("speculative_jit", False)),
            known_miscompile_class=str(b_assur_raw.get("known_miscompile_class", "low")),
        )
        profiles: dict[str, ProfileSpec] = {}
        for p_id, p_raw in b_raw.get("profiles", {}).items():
            default_ub = "none" if (p_id == "unsafe" or lang_assurance.memory_model == "manual-ub") else "partial"
            profiles[p_id] = ProfileSpec(
                name=p_id,
                kind=p_raw.get("kind", "compile"),
                build_cmd=list(p_raw.get("build_cmd", [])),
                multi_build_cmd=list(p_raw.get("multi_build_cmd", [])),
                incr_build_cmd=list(p_raw.get("incr_build_cmd", [])),
                sanitizer_build_cmd=list(p_raw.get("sanitizer_build_cmd", [])),
                run_cmd=list(p_raw.get("run_cmd", [])),
                run_jit_warmup_cmd=list(p_raw.get("run_jit_warmup_cmd", [])),
                env=dict(p_raw.get("env", {})),
                unsafe=bool(p_raw.get("unsafe", p_id == "unsafe")),
                requires_verified_source=bool(p_raw.get("requires_verified_source", False)),
                ub_checks_enabled=str(p_raw.get("ub_checks_enabled", default_ub)),
                aggressive_opt=bool(p_raw.get("aggressive_opt", p_id in ("max", "unsafe"))),
            )
        backends[b_id] = BackendSpec(
            id=b_id,
            label=b_raw.get("label", b_id),
            binary=b_raw["binary"],
            arches=list(b_raw.get("arches", ["x86_64", "aarch64"])),
            version_cmd=list(b_raw.get("version_cmd", [b_raw["binary"], "--version"])),
            cache_env=dict(b_raw.get("cache_env", {})),
            incr_cache_env=dict(b_raw.get("incr_cache_env", {})),
            profiles=profiles,
            assurance=b_assurance,
            opt_in=bool(b_raw.get("opt_in", False)),
            requires_gpu=bool(b_raw.get("requires_gpu", False)),
        )
    emitter_rel = data.get("stress_emitter")
    emitter = (lang_dir / emitter_rel) if emitter_rel else None
    emitters_map: dict[str, Path] = {}
    if emitter and emitter.exists():
        emitters_map["scale_funcs"] = emitter
    for tk, rel in (data.get("stress_emitters") or {}).items():
        ep = lang_dir / str(rel)
        if ep.exists():
            emitters_map[str(tk)] = ep
    # A task-specific generator can extend the legacy scale_funcs entry point.
    funcs = lang_dir / "stress_funcs_emitter.py"
    if funcs.is_file():
        emitter = emitters_map["scale_funcs"] = funcs
    return LangSpec(
        id=data["id"],
        label=data.get("label", data["id"]),
        family=data.get("family", "systems"),
        safety_tier=int(data.get("safety_tier", 0)),
        runtime_kind=data.get("runtime_kind", "aot"),
        source_extensions=list(data.get("source_extensions", [])),
        nix_shell=data.get("nix_shell", data["id"]),
        root_dir=lang_dir,
        stress_emitter=emitter if (emitter and emitter.exists()) else None,
        policy=policy,
        backends=backends,
        stress_emitters=emitters_map,
        assurance=lang_assurance,
    )


def load_all_langs() -> dict[str, LangSpec]:
    out: dict[str, LangSpec] = {}
    if not LANGS_DIR.exists():
        return out
    for d in sorted(LANGS_DIR.iterdir()):
        if d.is_dir() and (d / "lang.toml").exists():
            spec = load_lang(d)
            out[spec.id] = spec
    return out


def load_task(task_dir: Path) -> TaskSpec:
    data = tomllib.loads((task_dir / "task.toml").read_text())
    task_stdin_gen = data.get("stdin_generator")
    workloads: dict[str, WorkloadSpec] = {}
    for w_name, w_raw in data.get("workloads", {}).items():
        w_stdin_arg = w_raw.get("stdin_arg")
        workloads[w_name] = WorkloadSpec(
            name=w_name,
            arg=str(w_raw.get("arg", "")),
            stdin_file=w_raw.get("stdin_file"),
            stdin_generator=w_raw.get("stdin_generator", task_stdin_gen),
            stdin_arg=str(w_stdin_arg) if w_stdin_arg is not None else None,
            stdin_sha256=w_raw.get("stdin_sha256"),
            expected_sha256=w_raw.get("expected_sha256"),
            scale_n=w_raw.get("scale_n"),
            scale_m=w_raw.get("scale_m"),
        )
    scaling = data.get("scaling", {})
    return TaskSpec(
        id=data["id"],
        name=data.get("name", data["id"]),
        category=data.get("category", "numeric"),
        kind=data.get("kind", "runtime"),
        compare_mode=data.get("compare_mode", "exact"),
        default_arg=str(data.get("default_arg", "")),
        root_dir=task_dir,
        oracle_path=task_dir / "oracle.py",
        spec_path=task_dir / "spec.md",
        workloads=workloads,
        stdin_generator=task_stdin_gen,
        scaling_args=[str(a) for a in scaling.get("args", [])],
        min_output_distinct=int(scaling.get("min_output_distinct", 2)),
        float_rtol=float(data.get("float_rtol", 1e-9)),
        optional=bool(data.get("optional", False)),
        domain=data.get("domain"),
        allow_loopback_sockets=bool(data.get("allow_loopback_sockets", False)),
    )


def load_all_tasks() -> dict[str, TaskSpec]:
    out: dict[str, TaskSpec] = {}
    if not TASKS_DIR.exists():
        return out
    for d in sorted(TASKS_DIR.iterdir()):
        if d.is_dir() and (d / "task.toml").exists():
            spec = load_task(d)
            out[spec.id] = spec
    return out


def load_impl(impl_dir: Path, lang: str, task: str, track: str, variant: str = "") -> ImplSpec:
    data = tomllib.loads((impl_dir / "impl.toml").read_text())
    if "source_ref" in data:
        entry = (impl_dir / data["source_ref"]).resolve()
        sources = [entry]
    else:
        entry = (impl_dir / data["entry"]).resolve()
        if "sources" in data:
            sources = [(impl_dir / s).resolve() for s in data["sources"]]
        else:
            sources = [entry]
    v_slug = str(data.get("variant") or variant or "").strip()
    if v_slug and not VARIANT_RE.match(v_slug):
        raise ValueError(f"invalid variant slug {v_slug!r} in {impl_dir / 'impl.toml'}")
    mutation = None
    if "negative_mutation" in data:
        try:
            mutation = NegativeMutation(**data["negative_mutation"])
        except TypeError as exc:
            raise ValueError(f"invalid negative_mutation in {impl_dir}: {exc}") from exc
        if not all(isinstance(v, str) for v in (mutation.file, mutation.find, mutation.replace, mutation.profile)):
            raise ValueError(f"invalid negative_mutation strings in {impl_dir}")
        target = (impl_dir / mutation.file).resolve()
        if Path(mutation.file).is_absolute() or not target.is_relative_to(impl_dir.resolve()) or not target.is_file():
            raise ValueError(f"invalid negative_mutation file in {impl_dir}")
        if not mutation.find or mutation.find == mutation.replace or mutation.find not in target.read_text():
            raise ValueError(f"negative_mutation must change existing text in {target}")
        if not mutation.profile or type(mutation.timeout_s) is not int or mutation.timeout_s <= 0:
            raise ValueError(f"invalid negative_mutation profile or timeout in {impl_dir}")
    return ImplSpec(
        lang=lang,
        task=task,
        track=track,
        root_dir=impl_dir,
        entry=entry,
        sources=sources,
        variant=v_slug,
        badges=list(data.get("badges", [])),
        extra_flags=list(data.get("extra_flags", [])),
        backends=list(data.get("backends", [])),
        profiles=list(data.get("profiles", [])),
        jit_harness=bool(data.get("jit_harness", False)),
        is_verified_source=bool(data.get("is_verified_source", track == "verified")),
        negative_mutation=mutation,
        raw_disp_mode=bool(data.get("raw_disp_mode", track != "verified")),
    )


def discover_impls(
    langs: list[str] | None = None,
    tasks: list[str] | None = None,
    tracks: list[str] | None = None,
) -> list[ImplSpec]:
    out: list[ImplSpec] = []
    if not IMPLS_DIR.exists():
        return out
    for lang_d in sorted(IMPLS_DIR.iterdir()):
        if not lang_d.is_dir() or (langs and lang_d.name not in langs):
            continue
        for task_d in sorted(lang_d.iterdir()):
            if not task_d.is_dir() or (tasks and task_d.name not in tasks):
                continue
            for track_d in sorted(task_d.iterdir()):
                if not track_d.is_dir() or (tracks and track_d.name not in tracks):
                    continue
                if (track_d / "impl.toml").exists():
                    out.append(load_impl(track_d, lang_d.name, task_d.name, track_d.name))
                for var_d in sorted(track_d.iterdir()):
                    if var_d.is_dir() and (var_d / "impl.toml").exists():
                        out.append(load_impl(var_d, lang_d.name, task_d.name, track_d.name, variant=var_d.name))
    return out


def _run_capture(cmd: list[str], *, cwd: Path | None = None, timeout: int = 15) -> tuple[int, str, str] | None:
    """Run a probe command in its own process group so timeouts never leak child processes."""
    proc = subprocess.Popen(
        cmd,
        cwd=cwd,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
        start_new_session=True,
    )
    try:
        out, err = proc.communicate(timeout=timeout)
        return proc.returncode, out, err
    except subprocess.TimeoutExpired:
        try:
            os.killpg(proc.pid, signal.SIGKILL)
        except ProcessLookupError:
            pass
        proc.communicate()
        return None


def resolve_disp_binary() -> Path | None:
    env_bin = os.environ.get("DISP_NATIVE")
    if env_bin and Path(env_bin).is_file():
        return Path(env_bin).resolve()
    disp_sh = REPO_ROOT / "bin/disp"
    if disp_sh.is_file():
        try:
            res = _run_capture([str(disp_sh), "--compiler-path"], cwd=REPO_ROOT, timeout=60)
            if res is not None and res[0] == 0:
                p = Path(res[1].strip())
                if p.is_file():
                    return p.resolve()
        except Exception:
            pass
    cached = REPO_ROOT / ".disp-cache/native/disp"
    return cached.resolve() if cached.is_file() else None


def expand_template(
    cmd: list[str],
    *,
    src: Path | None = None,
    srcs: list[Path] | None = None,
    src_dir: Path | None = None,
    out: Path | None = None,
    build_dir: Path | None = None,
    disp_bin: Path | None = None,
    extra_flags: list[str] | None = None,
    iters: int | None = None,
    task_args: list[str] | None = None,
) -> list[str]:
    global_cache = os.environ.get("BENCH_GLOBAL_CACHE_DIR") or (
        str(build_dir / "global-cache") if build_dir is not None else ""
    )
    mapping = {
        "{src}": str(src) if src is not None else "",
        "{src_dir}": str(src_dir) if src_dir is not None else "",
        "{out}": str(out) if out is not None else "",
        "{build_dir}": str(build_dir) if build_dir is not None else "",
        "{global_cache_dir}": global_cache,
        "{repo_root}": str(REPO_ROOT),
        "{disp_bin}": str(disp_bin) if disp_bin is not None else "",
        "{iters}": str(iters) if iters is not None else "1",
    }
    res: list[str] = []
    for tok in cmd:
        if tok == "{srcs}":
            for p in (srcs or ([src] if src else [])):
                res.append(str(p))
            continue
        if tok == "{extra_flags}":
            res.extend(extra_flags or [])
            continue
        if tok == "{task_args}":
            res.extend(task_args or [])
            continue
        v = tok
        for k, rep in mapping.items():
            if k in v:
                v = v.replace(k, rep)
        res.append(v)
    return res


def find_raw_jsonl(shard_dir: Path) -> Path | None:
    """Return raw.jsonl.gz or raw.jsonl inside a shard directory, if present."""
    gz = shard_dir / "raw.jsonl.gz"
    if gz.is_file():
        return gz
    plain = shard_dir / "raw.jsonl"
    if plain.is_file():
        return plain
    return None


def iter_raw_jsonl(raw_path: Path):
    """Yield (lineno, stripped_line) from either plain .jsonl or gzipped .jsonl.gz."""
    if raw_path.suffix == ".gz":
        with gzip.open(raw_path, "rt", encoding="utf-8") as fh:
            for lineno, line in enumerate(fh, 1):
                s = line.strip()
                if s:
                    yield lineno, s
    else:
        with raw_path.open("r", encoding="utf-8") as fh:
            for lineno, line in enumerate(fh, 1):
                s = line.strip()
                if s:
                    yield lineno, s


def detect_machine_info(slug_override: str | None = None) -> dict[str, Any]:
    host = platform.node() or "unknown"
    arch = platform.machine()
    cpu_model = platform.processor() or "unknown"
    try:
        for line in Path("/proc/cpuinfo").read_text().splitlines():
            if line.startswith(("model name", "Model", "Hardware")):
                cpu_model = line.split(":", 1)[1].strip()
                break
    except OSError:
        pass
    logical = os.cpu_count() or 1
    physical = logical
    smt_active = None
    try:
        lscpu_out = subprocess.check_output(["lscpu"], text=True, timeout=5)
        cores_per_sock = None
        sockets = 1
        threads_per_core = None
        for ln in lscpu_out.splitlines():
            if ln.startswith("Model name:") and cpu_model in ("unknown", "", "aarch64", "x86_64"):
                cpu_model = ln.split(":", 1)[1].strip()
            elif ln.startswith("Core(s) per socket:"):
                cores_per_sock = int(ln.split(":", 1)[1].strip())
            elif ln.startswith("Socket(s):"):
                sockets = int(ln.split(":", 1)[1].strip())
            elif ln.startswith("Thread(s) per core:"):
                threads_per_core = int(ln.split(":", 1)[1].strip())
        if cores_per_sock is not None:
            physical = cores_per_sock * sockets
        if threads_per_core is not None:
            smt_active = threads_per_core > 1
    except Exception:
        pass

    mem_total_mb = 0
    try:
        for ln in Path("/proc/meminfo").read_text().splitlines():
            if ln.startswith("MemTotal:"):
                mem_total_mb = int(ln.split()[1]) // 1024
                break
    except OSError:
        pass

    governor = None
    try:
        governor = Path("/sys/devices/system/cpu/cpu0/cpufreq/scaling_governor").read_text().strip()
    except OSError:
        pass

    turbo = None
    for p, invert in (
        (Path("/sys/devices/system/cpu/cpufreq/boost"), False),
        (Path("/sys/devices/system/cpu/intel_pstate/no_turbo"), True),
    ):
        try:
            val = p.read_text().strip()
            turbo = (val == "0") if invert else (val == "1")
            break
        except OSError:
            pass

    os_pretty = platform.platform()
    try:
        for ln in Path("/etc/os-release").read_text().splitlines():
            if ln.startswith("PRETTY_NAME="):
                os_pretty = ln.split("=", 1)[1].strip().strip('"')
                break
    except OSError:
        pass

    has_battery = False
    ps_dir = Path("/sys/class/power_supply")
    if ps_dir.is_dir():
        try:
            has_battery = any(p.name.startswith("BAT") for p in ps_dir.iterdir())
        except OSError:
            pass

    perf_paranoid: int | None = None
    try:
        perf_paranoid = int(Path("/proc/sys/kernel/perf_event_paranoid").read_text().strip())
    except (OSError, ValueError):
        pass

    env_override = os.environ.get("BENCH_ENV_CLASS", "").strip()
    if env_override:
        env_class = env_override
        default_slug = re.sub(r"[^a-z0-9_-]+", "-", host.lower()).strip("-") or "host"
    elif os.environ.get("GITHUB_ACTIONS") == "true":
        env_class = "ci-vm"
        default_slug = f"github-ci-{arch}"
    elif has_battery:
        env_class = "laptop"
        default_slug = re.sub(r"[^a-z0-9_-]+", "-", host.lower()).strip("-") or "laptop"
    elif arch == "aarch64":
        env_class = "arm64-baremetal"
        default_slug = re.sub(r"[^a-z0-9_-]+", "-", host.lower()).strip("-") or "arm64-host"
    else:
        env_class = "baremetal"
        default_slug = re.sub(r"[^a-z0-9_-]+", "-", host.lower()).strip("-") or "host"

    slug = slug_override or os.environ.get("BENCH_MACHINE_SLUG") or default_slug
    return {
        "slug": slug,
        "hostname": host,
        "arch": arch,
        "cpu_model": cpu_model,
        "physical_cores": physical,
        "logical_cpus": logical,
        "mem_total_mb": mem_total_mb,
        "kernel": platform.release(),
        "os_pretty": os_pretty,
        "governor": governor,
        "turbo_enabled": turbo,
        "smt_active": smt_active,
        "perf_event_paranoid": perf_paranoid,
        "env_class": env_class,
    }


def backend_matches_impl(backend: BackendSpec, impl: ImplSpec) -> bool:
    """Return True if an implementation should run on `backend` (respecting `opt_in`)."""
    if impl.backends:
        return backend.id in impl.backends
    return not backend.opt_in


def has_cuda_gpu() -> bool:
    """Return True when both `nvcc` and a live NVIDIA GPU device are available."""
    if not shutil.which("nvcc"):
        return False
    if Path("/dev/nvidia0").exists():
        return True
    smi = shutil.which("nvidia-smi")
    if not smi:
        return False
    res = _run_capture([smi, "-L"], timeout=5)
    return bool(res is not None and res[0] == 0 and "GPU " in (res[1] or ""))


def probe_backend(lang: LangSpec, backend: BackendSpec, arch: str | None = None) -> dict[str, Any] | None:
    arch = arch or platform.machine()
    if arch not in backend.arches:
        return None
    if backend.requires_gpu and not has_cuda_gpu():
        return None
    if backend.binary == "{disp_bin}":
        disp = resolve_disp_binary()
        if disp is None:
            return None
        bin_path = disp
    else:
        found = shutil.which(backend.binary)
        if not found:
            return None
        bin_path = Path(found).resolve()
    version = "unknown"
    try:
        vcmd = expand_template(backend.version_cmd, disp_bin=bin_path)
        res = _run_capture(vcmd, timeout=15)
        if res is not None:
            out = (res[1] or res[2] or "").strip().splitlines()
            if out:
                version = out[0].strip()
    except Exception:
        pass
    nix_path = str(bin_path) if str(bin_path).startswith("/nix/store/") else None
    return {
        "lang": lang.id,
        "backend": backend.id,
        "label": backend.label,
        "binary_path": str(bin_path),
        "binary_sha256": sha256_file(bin_path) if bin_path.is_file() else "",
        "version": version,
        "nix_store_path": nix_path,
    }
