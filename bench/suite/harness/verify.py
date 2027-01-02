#!/usr/bin/env python
"""Zero-trust 4-tier cross-language benchmark verifier CLI."""

from __future__ import annotations

import argparse
import base64
from collections import defaultdict
import concurrent.futures
import json
import math
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile
import threading
from typing import Any

if __package__ in (None, ""):
    _HARNESS_DIR = Path(__file__).resolve().parent
    if str(_HARNESS_DIR) not in sys.path:
        sys.path.insert(0, str(_HARNESS_DIR))
    import schema  # type: ignore[import-not-found]
else:
    from . import schema

HASH_COMMENT_EXTS = {
    ".py",
    ".rb",
    ".sh",
    ".bash",
    ".pl",
    ".jl",
    ".nim",
    ".cr",
    ".r",
    ".ex",
    ".exs",
    ".awk",
    ".toml",
    ".yaml",
    ".yml",
}
C_LIKE_EXTS = {
    ".c",
    ".h",
    ".cc",
    ".cpp",
    ".cxx",
    ".hpp",
    ".rs",
    ".go",
    ".java",
    ".js",
    ".mjs",
    ".cjs",
    ".ts",
    ".zig",
    ".swift",
    ".kt",
    ".cs",
    ".d",
    ".disp",
    ".scala",
    ".v",
    ".odin",
    ".gleam",
    ".dart",
    ".php",
    ".m",
    ".mm",
}
DASH_COMMENT_EXTS = {".hs", ".lua", ".ada", ".adb", ".ads", ".lean", ".sql", ".elm"}
PAREN_STAR_EXTS = {".ml", ".mli", ".fs", ".fsx", ".sml", ".pas"}

C_PREPROC_RE = re.compile(
    r"^\s*#\s*(?:include|define|undef|if|ifdef|ifndef|else|elif|endif|pragma|line|error|warning|import)\b"
)
RUST_ATTR_RE = re.compile(r"^\s*#!?\[")
READELF_NEEDED_RE = re.compile(r"\(NEEDED\)\s+Shared library:\s+\[([^\]]+)\]")
STRACE_SYSCALL_RE = re.compile(r"^(?:\[pid\s+\d+\]\s+|\d+\s+)?(execve|socket|connect)\(")
STRACE_EXECVE_PATH_RE = re.compile(r'^(?:\[pid\s+\d+\]\s+|\d+\s+)?execve\("([^"]+)"')
BEAM_SMP_DIR_RE = re.compile(
    r"^((?:/nix/store/[^/]+-erlang-[^/]+/lib|/usr/(?:local/)?lib)/erlang/erts-[^/]+/bin)/beam\.smp$"
)
PTRACE_DENIED_MARKERS = (
    "Operation not permitted",
    "PTRACE_TRACEME",
    "ptrace_scope",
    "attach: Operation not permitted",
    "Could not attach to process",
)
TIER4_PROFILES = ("dev", "opt", "max", "verified")


def parse_csv_arg(val: str | None) -> list[str] | None:
    if not val:
        return None
    items = [x.strip() for x in val.split(",") if x.strip()]
    return items or None


def strip_comments(text: str, ext: str = "") -> str:
    """Strip //, /* */, and # comments while preserving line numbers and preprocessor directives."""
    ext_l = ext.lower()
    use_hash = ext_l in HASH_COMMENT_EXTS
    use_c = ext_l in C_LIKE_EXTS or (not use_hash and ext_l not in DASH_COMMENT_EXTS and ext_l not in PAREN_STAR_EXTS)
    use_dash = ext_l in DASH_COMMENT_EXTS
    use_paren_star = ext_l in PAREN_STAR_EXTS
    # When extension is unknown, strip '#' only when it is not a C preprocessor directive or Rust attr.
    ambiguous_hash = ext_l == ""

    out: list[str] = []
    i = 0
    n = len(text)
    in_str: str | None = None
    in_block = False
    block_end = "*/"
    line_start = 0

    while i < n:
        ch = text[i]
        nxt = text[i + 1] if i + 1 < n else ""

        if in_block:
            if ch == "\n":
                out.append("\n")
                i += 1
                line_start = i
                continue
            if text.startswith(block_end, i):
                in_block = False
                i += len(block_end)
                out.append(" ")
                continue
            i += 1
            continue

        if in_str is not None:
            out.append(ch)
            if ch == "\\" and i + 1 < n:
                out.append(text[i + 1])
                i += 2
                continue
            if ch == in_str:
                in_str = None
            elif ch == "\n":
                line_start = i + 1
            i += 1
            continue

        # Handle string literals (skip single-quote in Rust/OCaml/Lean where 'a or x' is not a string).
        if ch == '"' or (ch == "'" and ext_l not in (".rs", ".ml", ".mli", ".fs", ".hs", ".disp", ".lean")):
            in_str = ch
            out.append(ch)
            i += 1
            continue

        if use_c and ch == "/" and nxt == "*":
            in_block = True
            block_end = "*/"
            i += 2
            continue

        if ext_l == ".lean" and ch == "/" and nxt == "-":
            in_block = True
            block_end = "-/"
            i += 2
            continue

        if use_paren_star and ch == "(" and nxt == "*":
            in_block = True
            block_end = "*)"
            i += 2
            continue

        if use_c and ch == "/" and nxt == "/":
            while i < n and text[i] != "\n":
                i += 1
            continue

        if use_dash and ch == "-" and nxt == "-":
            while i < n and text[i] != "\n":
                i += 1
            continue

        if ch == "#" and (use_hash or ambiguous_hash):
            nl = text.find("\n", i)
            line_end = n if nl == -1 else nl
            if ambiguous_hash:
                line_slice = text[line_start:line_end]
                if C_PREPROC_RE.match(line_slice) or RUST_ATTR_RE.match(line_slice):
                    out.append(ch)
                    i += 1
                    continue
            i = line_end
            continue

        out.append(ch)
        if ch == "\n":
            line_start = i + 1
        i += 1

    return "".join(out)


def check_static_policy(
    lang: schema.LangSpec,
    impl: schema.ImplSpec,
    profile: schema.ProfileSpec | None = None,
) -> list[str]:
    """Tier 0 static policy checks: banned regex patterns, badges, and unsafe profile."""
    errors: list[str] = []
    track = impl.track

    # Reject non-empty badges on strict-algo or idiomatic-safe.
    if track in ("strict-algo", "idiomatic-safe") and impl.badges:
        errors.append(f"track '{track}' forbids non-empty badges, found: {impl.badges}")

    # Reject unsafe profile on safe tracks.
    if profile is not None and (profile.unsafe or profile.name == "unsafe"):
        if track in ("strict-algo", "idiomatic-safe", "verified"):
            errors.append(f"profile '{profile.name}' (unsafe) is forbidden on track '{track}'")

    if track in ("strict-algo", "verified"):
        ban_patterns = lang.policy.strict_algo_ban
    elif track == "idiomatic-safe":
        ban_patterns = lang.policy.idiomatic_safe_ban
    else:
        ban_patterns = []

    if ban_patterns:
        compiled = [(pat, re.compile(pat)) for pat in ban_patterns]
        for src in impl.sources:
            if not src.exists():
                errors.append(f"missing source file: {src}")
                continue
            raw = src.read_text(errors="replace")
            stripped = strip_comments(raw, src.suffix)
            for lineno, line in enumerate(stripped.splitlines(), start=1):
                for pat, rx in compiled:
                    if rx.search(line):
                        errors.append(f"{src.name}:{lineno}: banned pattern /{pat}/ matched: {line.strip()[:80]}")
    return errors


def parse_readelf_needed(readelf_stdout: str) -> list[str]:
    """Extract NEEDED shared library names from `readelf -d` output."""
    return READELF_NEEDED_RE.findall(readelf_stdout)


def is_elf_binary(path: Path) -> bool:
    try:
        with path.open("rb") as f:
            return f.read(4) == b"\x7fELF"
    except OSError:
        return False


def check_elf_needed(binary: Path, allowed_patterns: list[str]) -> tuple[list[str], list[str]]:
    """Audit ELF NEEDED shared libraries against allowed regex list.

    Returns (errors, warnings).
    """
    if not allowed_patterns or not binary.is_file() or not is_elf_binary(binary):
        return [], []
    readelf = shutil.which("readelf")
    if not readelf:
        return [], ["readelf not found on PATH; skipped ELF NEEDED audit"]
    try:
        proc = subprocess.run([readelf, "-d", str(binary)], capture_output=True, text=True, timeout=15)
    except Exception as exc:
        return [], [f"readelf invocation failed: {exc}"]
    if proc.returncode != 0:
        return [], [f"readelf returned {proc.returncode}: {proc.stderr.strip()}"]
    needed = parse_readelf_needed(proc.stdout)
    compiled = [re.compile(p) for p in allowed_patterns]
    errors: list[str] = []
    for lib in needed:
        if not any(rx.search(lib) for rx in compiled):
            errors.append(f"disallowed ELF NEEDED shared library: {lib}")
    return errors, []


def analyze_strace_log(trace_text: str, *, allow_loopback: bool = False) -> tuple[int, list[str]]:
    """Parse strace log for execve/socket/connect violations.

    Allows benign local runtime startup probes (AF_UNIX socket creation and
    connect to /var/run/nscd/socket or lttng-ust-sock-*), NixOS's single
    wrapper-to-dotnet execve handoff, and BEAM's single unconditional
    beam.smp -> sibling erl_child_setup spawn. When `allow_loopback=True`
    (for local loopback HTTP/concurrency tasks), permits AF_INET/AF_INET6
    sockets and connects strictly to 127.0.0.1 / ::1 while still rejecting
    every non-loopback address and unexpected subprocess execve calls.

    Returns (execve_count, violations).
    """
    execve_count = 0
    first_exec_nix_dotnet_wrapper = False
    allowed_beam_child: str | None = None
    violations: list[str] = []
    for line in trace_text.splitlines():
        s = line.strip()
        m = STRACE_SYSCALL_RE.match(s)
        if not m:
            continue
        sc = m.group(1)
        if sc == "execve":
            execve_count += 1
            m_path = STRACE_EXECVE_PATH_RE.match(s)
            exec_path = m_path.group(1) if m_path else ""
            if execve_count == 1:
                if "/nix/store/" in s and "dotnet" in s and "/bin/dotnet" in s:
                    first_exec_nix_dotnet_wrapper = True
                m_beam = BEAM_SMP_DIR_RE.match(exec_path)
                if m_beam and ".." not in exec_path.split("/"):
                    allowed_beam_child = f"{m_beam.group(1)}/erl_child_setup"
            elif execve_count == 2 and first_exec_nix_dotnet_wrapper and "/share/dotnet/dotnet" in s:
                continue
            elif execve_count == 2 and allowed_beam_child and exec_path == allowed_beam_child:
                continue
            else:
                violations.append(f"unexpected subprocess execve (#{execve_count}): {s[:120]}")
        elif sc == "socket":
            if "socket(AF_UNIX," in s:
                continue
            if allow_loopback and ("socket(AF_INET," in s or "socket(AF_INET6," in s):
                continue
            violations.append(f"forbidden network/socket syscall '{sc}': {s[:120]}")
        elif sc == "connect":
            if "sa_family=AF_UNIX" in s and (
                "/var/run/nscd/socket" in s
                or "lttng-ust-sock-" in s
                or "/tmp/nvidia-mps/control" in s
            ):
                continue
            if allow_loopback and (
                ('sa_family=AF_INET,' in s and 'inet_addr("127.0.0.1")' in s)
                or ('sa_family=AF_INET6,' in s and '"::1"' in s)
                or "sa_family=AF_UNSPEC" in s
            ):
                continue
            violations.append(f"forbidden network/socket syscall '{sc}': {s[:120]}")
    return execve_count, violations


def build_capped_cmd(
    cmd: list[str],
    mem_max: str = "2G",
    timeout_s: int = 60,
    extra_env: dict[str, str] | None = None,
) -> tuple[list[str], dict[str, str]]:
    """Wrap command in scripts/capped.sh (or fallback timeout) with memory & time limits."""
    env = os.environ.copy()
    if extra_env:
        env.update(extra_env)
    env["DISP_MEM_MAX"] = mem_max
    env["DISP_TIMEOUT"] = str(timeout_s)
    capped = schema.REPO_ROOT / "scripts/capped.sh"
    if capped.is_file():
        return ["bash", str(capped), *cmd], env
    timeout_bin = shutil.which("timeout")
    if timeout_bin and timeout_s > 0:
        return [timeout_bin, f"{timeout_s}s", *cmd], env
    return cmd, env


def run_capped(
    cmd: list[str],
    *,
    cwd: Path | None = None,
    stdin_bytes: bytes | None = None,
    mem_max: str = "2G",
    timeout_s: int = 60,
    extra_env: dict[str, str] | None = None,
) -> subprocess.CompletedProcess[bytes]:
    wrapped, env = build_capped_cmd(cmd, mem_max=mem_max, timeout_s=timeout_s, extra_env=extra_env)
    return subprocess.run(
        wrapped,
        cwd=cwd,
        input=stdin_bytes,
        capture_output=True,
        env=env,
        timeout=timeout_s + 15 if timeout_s > 0 else None,
    )


def check_strace_vector(
    run_cmd: list[str],
    arg: str,
    stdin_bytes: bytes,
    *,
    cwd: Path,
    mem_max: str,
    timeout_s: int,
    extra_env: dict[str, str] | None,
    strict_strace: bool,
    allow_loopback: bool = False,
) -> tuple[list[str], list[str]]:
    """Run 1 public vector under strace and assert only initial execve + zero sockets."""
    strace_bin = shutil.which("strace")
    if not strace_bin:
        msg = "strace not installed on PATH"
        return ([msg], []) if strict_strace else ([], [f"skipped strace audit ({msg})"])

    full_cmd = list(run_cmd) + ([arg] if arg != "" else [])
    with tempfile.NamedTemporaryFile(prefix="bench_strace_", suffix=".log", delete=False) as tf:
        trace_path = Path(tf.name)
    try:
        scmd = [strace_bin, "-f", "-e", "trace=execve,socket,connect", "-o", str(trace_path), "--", *full_cmd]
        try:
            proc = run_capped(
                scmd,
                cwd=cwd,
                stdin_bytes=stdin_bytes if stdin_bytes else None,
                mem_max=mem_max,
                timeout_s=timeout_s,
                extra_env=extra_env,
            )
        except subprocess.TimeoutExpired:
            return [f"strace run timed out after {timeout_s}s"], []

        stderr_text = proc.stderr.decode("utf-8", errors="replace")
        if any(m in stderr_text for m in PTRACE_DENIED_MARKERS):
            msg = f"ptrace blocked by environment: {stderr_text.strip()[:160]}"
            return ([msg], []) if strict_strace else ([], [f"skipped strace audit ({msg})"])

        trace_text = trace_path.read_text(errors="replace") if trace_path.exists() else ""
        if proc.returncode != 0 and not trace_text.strip():
            msg = f"strace exited {proc.returncode}: {stderr_text.strip()[:160]}"
            return ([msg], []) if strict_strace else ([], [f"skipped strace audit ({msg})"])

        execve_count, violations = analyze_strace_log(trace_text, allow_loopback=allow_loopback)
        if execve_count == 0 and not violations:
            msg = "strace captured zero execve events (ptrace restricted?)"
            return ([msg], []) if strict_strace else ([], [msg])
        return violations, []
    finally:
        try:
            trace_path.unlink(missing_ok=True)
        except OSError:
            pass


def compare_output(
    actual: bytes,
    expected_sha256: str | None,
    expected_bytes: bytes | None,
    compare_mode: str = "exact",
    float_rtol: float = 1e-9,
) -> tuple[bool, str]:
    """Compare program stdout against oracle expectation (exact bytes or float_lines)."""
    actual_sha = schema.sha256_bytes(actual)
    if compare_mode == "float_lines" and expected_bytes is not None:
        a_lines = actual.decode("utf-8", errors="replace").splitlines()
        e_lines = expected_bytes.decode("utf-8", errors="replace").splitlines()
        if len(a_lines) != len(e_lines):
            return False, f"line count mismatch: got {len(a_lines)}, expected {len(e_lines)}"
        for idx, (al, el) in enumerate(zip(a_lines, e_lines), start=1):
            if al == el:
                continue
            a_toks = al.split()
            e_toks = el.split()
            if len(a_toks) != len(e_toks):
                return False, f"line {idx}: token mismatch got={al!r} expected={el!r}"
            for at, et in zip(a_toks, e_toks):
                if at == et:
                    continue
                try:
                    af, ef = float(at), float(et)
                except ValueError:
                    return False, f"line {idx}: text mismatch got={al!r} expected={el!r}"
                if not math.isclose(af, ef, rel_tol=float_rtol, abs_tol=1e-12):
                    return False, f"line {idx}: float mismatch got={af} expected={ef} (rtol={float_rtol})"
        return True, "ok"

    if expected_sha256 and actual_sha != expected_sha256:
        preview = actual[:80].decode("utf-8", errors="replace").replace("\n", "\\n")
        return False, f"sha256 mismatch: got {actual_sha[:12]} expected {expected_sha256[:12]} (out={preview!r})"
    if expected_bytes is not None and actual != expected_bytes:
        return False, f"byte mismatch: len got={len(actual)} expected={len(expected_bytes)}"
    return True, "ok"


def invoke_oracle_vectors(
    oracle_path: Path,
    split: str,
    *,
    seed: int = 42,
    count: int = 12,
    extra_args: list[str] | None = None,
) -> list[dict[str, Any]]:
    cmd = [sys.executable, str(oracle_path), "vectors", "--split", split]
    if split == "fuzz":
        cmd.extend(["--seed", str(seed), "--count", str(count)])
    if extra_args:
        cmd.extend(extra_args)
    proc = subprocess.run(cmd, capture_output=True, text=True, timeout=60)
    if proc.returncode != 0:
        raise RuntimeError(f"oracle {oracle_path} vectors --split {split} failed: {proc.stderr.strip()}")
    return json.loads(proc.stdout)


def invoke_oracle_run(
    oracle_path: Path,
    arg: str,
    stdin_bytes: bytes = b"",
    extra_args: list[str] | None = None,
) -> bytes:
    cmd = [sys.executable, str(oracle_path), "run"]
    if extra_args:
        cmd.extend(extra_args)
    if arg != "":
        cmd.append(arg)
    proc = subprocess.run(cmd, input=stdin_bytes if stdin_bytes else None, capture_output=True, timeout=60)
    if proc.returncode != 0:
        raise RuntimeError(f"oracle {oracle_path} run {arg!r} failed: {proc.stderr.decode(errors='replace')}")
    return proc.stdout


def _expand_env(env_map: dict[str, str], *, build_dir: Path, src_dir: Path, disp_bin: Path | None) -> dict[str, str]:
    out: dict[str, str] = {}
    for k, v in env_map.items():
        expanded = schema.expand_template([v], build_dir=build_dir, src_dir=src_dir, disp_bin=disp_bin)[0]
        out[k] = expanded
    return out


def _stage_sources(impl: schema.ImplSpec, src_dir: Path) -> tuple[Path, list[Path], Path]:
    """Copy implementation sources into an isolated directory, keeping out-of-tree source_refs in place."""
    root_res = impl.root_dir.resolve()
    entry_res = impl.entry.resolve()
    try:
        entry_res.relative_to(root_res)
        in_tree = True
    except ValueError:
        in_tree = False
    if not in_tree:
        return entry_res, [s.resolve() for s in impl.sources], entry_res.parent

    src_dir.mkdir(parents=True, exist_ok=True)
    staged_sources: list[Path] = []
    staged_entry: Path | None = None
    for s in impl.sources:
        try:
            rel = s.resolve().relative_to(root_res)
            dst = src_dir / rel
        except ValueError:
            dst = src_dir / s.name
        dst.parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(s, dst)
        staged_sources.append(dst)
        if s.resolve() == entry_res:
            staged_entry = dst
    if staged_entry is None:
        staged_entry = staged_sources[0]
    return staged_entry, staged_sources, src_dir


def build_impl(
    lang: schema.LangSpec,
    backend: schema.BackendSpec,
    profile: schema.ProfileSpec,
    impl: schema.ImplSpec,
    work_dir: Path,
    *,
    disp_bin: Path | None,
    mem_max: str,
    timeout_s: int,
) -> tuple[bool, Path, list[str], dict[str, str], str]:
    """Build an implementation in work_dir.

    Returns (ok, out_path, run_cmd, run_env, error_msg).
    """
    src_dir = work_dir / "src"
    build_dir = work_dir / "build"
    build_dir.mkdir(parents=True, exist_ok=True)
    staged_entry, staged_sources, effective_src_dir = _stage_sources(impl, src_dir)
    out_path = build_dir / f"{impl.task}_{lang.id}_{backend.id}_{profile.name}.bin"

    extra_flags = impl.extra_flags if impl.track == "tuned" else []
    raw_env = dict(backend.cache_env)
    raw_env.update(profile.env)
    build_env = _expand_env(raw_env, build_dir=build_dir, src_dir=effective_src_dir, disp_bin=disp_bin)

    template = profile.multi_build_cmd if (len(staged_sources) > 1 and profile.multi_build_cmd) else profile.build_cmd
    if template:
        cmd = schema.expand_template(
            template,
            src=staged_entry,
            srcs=staged_sources,
            src_dir=effective_src_dir,
            out=out_path,
            build_dir=build_dir,
            disp_bin=disp_bin,
            extra_flags=extra_flags,
        )
        if lang.id == "disp" and not impl.raw_disp_mode:
            cmd = [tok for tok in cmd if tok != "--raw"]
        try:
            proc = run_capped(cmd, cwd=work_dir, mem_max=mem_max, timeout_s=timeout_s, extra_env=build_env)
        except subprocess.TimeoutExpired:
            return False, out_path, [], build_env, f"build timed out after {timeout_s}s"
        if proc.returncode != 0:
            err = (proc.stderr or proc.stdout).decode("utf-8", errors="replace").strip()
            return False, out_path, [], build_env, f"build exited {proc.returncode}: {err[:240]}"

    run_template = profile.run_cmd or (["{out}"] if profile.kind != "check" else [])
    run_cmd = schema.expand_template(
        run_template,
        src=staged_entry,
        srcs=staged_sources,
        src_dir=effective_src_dir,
        out=out_path,
        build_dir=build_dir,
        disp_bin=disp_bin,
        extra_flags=extra_flags,
    )
    run_env = _expand_env(dict(profile.env), build_dir=build_dir, src_dir=effective_src_dir, disp_bin=disp_bin)
    return True, out_path, run_cmd, run_env, ""


SANITIZER_ENV = {
    "ASAN_OPTIONS": "detect_leaks=0:halt_on_error=1:exitcode=77:abort_on_error=0",
    "UBSAN_OPTIONS": "print_stacktrace=1:halt_on_error=1:exitcode=78",
}


def build_sanitizer_impl(
    lang: schema.LangSpec,
    backend: schema.BackendSpec,
    profile: schema.ProfileSpec,
    impl: schema.ImplSpec,
    work_dir: Path,
    *,
    disp_bin: Path | None,
    mem_max: str,
    timeout_s: int,
) -> tuple[bool, bool, Path, list[str], dict[str, str], str]:
    """Build an implementation with sanitizers (ASan+UBSan or ReleaseSafe) if declared.

    Returns (applicable, ok, out_path, run_cmd, run_env, error_msg).
    """
    san_template = profile.sanitizer_build_cmd
    if not san_template:
        opt_p = backend.profiles.get("opt")
        if opt_p is not None:
            san_template = opt_p.sanitizer_build_cmd
    if not san_template:
        return False, True, work_dir, [], {}, ""

    src_dir = work_dir / "src"
    build_dir = work_dir / "build"
    build_dir.mkdir(parents=True, exist_ok=True)
    staged_entry, staged_sources, effective_src_dir = _stage_sources(impl, src_dir)
    out_path = build_dir / f"{impl.task}_{lang.id}_{backend.id}_{profile.name}.san.bin"

    extra_flags = impl.extra_flags if impl.track == "tuned" else []
    raw_env = dict(backend.cache_env)
    raw_env.update(profile.env)
    build_env = _expand_env(raw_env, build_dir=build_dir, src_dir=effective_src_dir, disp_bin=disp_bin)

    cmd = schema.expand_template(
        san_template,
        src=staged_entry,
        srcs=staged_sources,
        src_dir=effective_src_dir,
        out=out_path,
        build_dir=build_dir,
        disp_bin=disp_bin,
        extra_flags=extra_flags,
    )
    try:
        proc = run_capped(cmd, cwd=work_dir, mem_max=mem_max, timeout_s=timeout_s, extra_env=build_env)
    except subprocess.TimeoutExpired:
        return True, False, out_path, [], build_env, f"sanitizer build timed out after {timeout_s}s"
    if proc.returncode != 0:
        err = (proc.stderr or proc.stdout).decode("utf-8", errors="replace").strip()
        return True, False, out_path, [], build_env, f"sanitizer build exited {proc.returncode}: {err[:240]}"

    run_template = profile.run_cmd or ["{out}"]
    run_cmd = schema.expand_template(
        run_template,
        src=staged_entry,
        srcs=staged_sources,
        src_dir=effective_src_dir,
        out=out_path,
        build_dir=build_dir,
        disp_bin=disp_bin,
        extra_flags=extra_flags,
    )
    run_env = _expand_env(dict(profile.env), build_dir=build_dir, src_dir=effective_src_dir, disp_bin=disp_bin)
    run_env.update(SANITIZER_ENV)
    return True, True, out_path, run_cmd, run_env, ""


def execute_vector(
    run_cmd: list[str],
    arg: str,
    stdin_bytes: bytes,
    *,
    cwd: Path,
    mem_max: str,
    timeout_s: int,
    extra_env: dict[str, str] | None = None,
) -> tuple[bool, bytes, str]:
    cmd = list(run_cmd) + ([arg] if arg != "" else [])
    try:
        proc = run_capped(
            cmd,
            cwd=cwd,
            stdin_bytes=stdin_bytes if stdin_bytes else None,
            mem_max=mem_max,
            timeout_s=timeout_s,
            extra_env=extra_env,
        )
    except subprocess.TimeoutExpired:
        return False, b"", f"execution timed out after {timeout_s}s"
    if proc.returncode != 0:
        err = proc.stderr.decode("utf-8", errors="replace").strip()
        return False, proc.stdout, f"exited {proc.returncode}: {err[:200]}"
    return True, proc.stdout, ""


def _decode_vector(vec: dict[str, Any]) -> tuple[str, bytes, str | None, bytes | None]:
    arg = str(vec.get("arg", ""))
    stdin_b = base64.b64decode(vec["stdin_b64"]) if vec.get("stdin_b64") else b""
    exp_sha = vec.get("expected_sha256")
    exp_b = base64.b64decode(vec["expected_b64"]) if vec.get("expected_b64") else None
    return arg, stdin_b, exp_sha, exp_b


def verify_scale_funcs_emitter(
    lang: schema.LangSpec,
    backend: schema.BackendSpec,
    profile: schema.ProfileSpec,
    scale_task: schema.TaskSpec,
    *,
    scale_n: int,
    disp_bin: Path | None,
    mem_max: str,
    timeout_s: int,
) -> dict[str, Any]:
    """Verify a compile-stress emitter across edit=none, leaf, shared, and bad."""
    res: dict[str, Any] = {
        "task": scale_task.id,
        "lang": lang.id,
        "backend": backend.id,
        "profile": profile.name,
        "scale_n": scale_n,
        "passed": True,
        "edits": {},
        "errors": [],
    }
    emitter = lang.emitter_for(scale_task.id)
    if emitter is None or not emitter.exists():
        res["passed"] = False
        res["errors"].append(f"missing emitter for {scale_task.id}")
        return res

    with tempfile.TemporaryDirectory(prefix=f"bench_{scale_task.id}_{lang.id}_") as td:
        root = Path(td)
        src_dir = root / "src"
        build_dir = root / "build"
        src_dir.mkdir()
        build_dir.mkdir()
        out_path = build_dir / f"{scale_task.id}_{lang.id}_{backend.id}.bin"

        none_hashes: dict[str, str] = {}
        for edit in ("none", "leaf", "shared", "bad"):
            emit_cmd = [
                sys.executable,
                str(emitter),
                "--funcs",
                str(scale_n),
                "--modules",
                "4",
                "--out-dir",
                str(src_dir),
                "--edit",
                edit,
            ]
            if "--seed" in emitter.read_text():
                emit_cmd.extend(["--seed", os.getenv("DISP_STRESS_SEED", "0")])
            e_proc = subprocess.run(emit_cmd, capture_output=True, text=True, timeout=60)
            if e_proc.returncode != 0:
                msg = f"edit={edit}: emitter failed ({e_proc.returncode}): {e_proc.stderr.strip()[:200]}"
                res["edits"][edit] = {"passed": False, "error": msg}
                res["errors"].append(msg)
                res["passed"] = False
                continue

            try:
                manifest = json.loads(e_proc.stdout)
                entry = Path(manifest["entry"])
                sources = [Path(s) for s in manifest.get("sources", [manifest["entry"]])]
            except Exception as exc:
                msg = f"edit={edit}: invalid emitter JSON: {exc}"
                res["edits"][edit] = {"passed": False, "error": msg}
                res["errors"].append(msg)
                res["passed"] = False
                continue

            # Verify single-file edit isolation: edit=leaf must change exactly 1 file vs edit=none.
            cur_hashes = {
                str(p.relative_to(src_dir) if p.is_relative_to(src_dir) else p.name): schema.sha256_file(p)
                for p in sources
                if p.is_file()
            }
            if edit == "none":
                none_hashes = cur_hashes
            elif edit == "leaf" and none_hashes:
                changed = sorted(
                    k for k in set(none_hashes) | set(cur_hashes) if none_hashes.get(k) != cur_hashes.get(k)
                )
                if len(changed) != 1:
                    msg = f"edit=leaf modified {len(changed)} file(s) ({', '.join(changed)}), expected exactly 1"
                    res["edits"][edit] = {"passed": False, "error": msg, "changed_files": changed}
                    res["errors"].append(msg)
                    res["passed"] = False
                    continue

            raw_env = dict(backend.cache_env)
            raw_env.update(profile.env)
            build_env = _expand_env(raw_env, build_dir=build_dir, src_dir=src_dir, disp_bin=disp_bin)
            template = (
                profile.multi_build_cmd
                if (len(sources) > 1 and profile.multi_build_cmd)
                else profile.build_cmd
            )
            if template:
                bcmd = schema.expand_template(
                    template,
                    src=entry,
                    srcs=sources,
                    src_dir=src_dir,
                    out=out_path,
                    build_dir=build_dir,
                    disp_bin=disp_bin,
                )
                try:
                    b_proc = run_capped(bcmd, cwd=root, mem_max=mem_max, timeout_s=timeout_s, extra_env=build_env)
                except subprocess.TimeoutExpired:
                    msg = f"edit={edit}: build timed out"
                    res["edits"][edit] = {"passed": False, "error": msg}
                    res["errors"].append(msg)
                    res["passed"] = False
                    continue
            else:
                # Interpreter language: check syntax/run on bad edit.
                b_proc = None

            if edit == "bad":
                if b_proc is not None:
                    if b_proc.returncode == 0:
                        msg = "edit=bad unexpectedly compiled with exit 0"
                        res["edits"][edit] = {"passed": False, "error": msg}
                        res["errors"].append(msg)
                        res["passed"] = False
                    else:
                        res["edits"][edit] = {"passed": True, "exit_code": b_proc.returncode}
                else:
                    # Interpreted language: running bad edit must fail.
                    rcmd = schema.expand_template(
                        profile.run_cmd,
                        src=entry,
                        srcs=sources,
                        src_dir=src_dir,
                        out=out_path,
                        build_dir=build_dir,
                        disp_bin=disp_bin,
                    )
                    ok, _, _ = execute_vector(
                        rcmd, "1", b"", cwd=root, mem_max=mem_max, timeout_s=timeout_s, extra_env=profile.env
                    )
                    if ok:
                        msg = "edit=bad unexpectedly ran with exit 0"
                        res["edits"][edit] = {"passed": False, "error": msg}
                        res["errors"].append(msg)
                        res["passed"] = False
                    else:
                        res["edits"][edit] = {"passed": True}
                continue

            if b_proc is not None and b_proc.returncode != 0:
                err = (b_proc.stderr or b_proc.stdout).decode("utf-8", errors="replace").strip()
                msg = f"edit={edit}: build failed ({b_proc.returncode}): {err[:200]}"
                res["edits"][edit] = {"passed": False, "error": msg}
                res["errors"].append(msg)
                res["passed"] = False
                continue

            rcmd = schema.expand_template(
                profile.run_cmd or ["{out}"],
                src=entry,
                srcs=sources,
                src_dir=src_dir,
                out=out_path,
                build_dir=build_dir,
                disp_bin=disp_bin,
            )
            try:
                vecs = invoke_oracle_vectors(
                    scale_task.oracle_path,
                    "public",
                    extra_args=["--funcs", str(scale_n), "--edit", edit],
                )
            except Exception as exc:
                msg = f"edit={edit}: oracle error: {exc}"
                res["edits"][edit] = {"passed": False, "error": msg}
                res["errors"].append(msg)
                res["passed"] = False
                continue

            edit_ok = True
            edit_err = ""
            run_env_scale = _expand_env(dict(profile.env), build_dir=build_dir, src_dir=root, disp_bin=disp_bin)
            for v in vecs:
                arg, stdin_b, exp_sha, exp_b = _decode_vector(v)
                ok, out_b, err = execute_vector(
                    rcmd, arg, stdin_b, cwd=root, mem_max=mem_max, timeout_s=timeout_s, extra_env=run_env_scale
                )
                if not ok:
                    edit_ok = False
                    edit_err = f"edit={edit} arg={arg}: {err}"
                    break
                matched, diff_msg = compare_output(out_b, exp_sha, exp_b, "exact")
                if not matched:
                    edit_ok = False
                    edit_err = f"edit={edit} arg={arg}: {diff_msg}"
                    break
            res["edits"][edit] = {"passed": edit_ok, **({"error": edit_err} if edit_err else {})}
            if not edit_ok:
                res["errors"].append(edit_err)
                res["passed"] = False
    return res


def run_verification(
    *,
    langs: list[str] | None = None,
    backends: list[str] | None = None,
    tasks: list[str] | None = None,
    tracks: list[str] | None = None,
    profiles: list[str] | None = None,
    tiers: set[int] | None = None,
    fuzz_seed: int = 42,
    fuzz_count: int = 12,
    scale_n: int = 64,
    mem_max: str = "2G",
    timeout_s: int = 60,
    strict_strace: bool = False,
    jobs: int = 1,
) -> dict[str, Any]:
    """Run requested verification tiers across selected implementations."""
    active_tiers = tiers if tiers is not None else {0, 1, 2, 3, 4}
    prev_global_cache = os.environ.get("BENCH_GLOBAL_CACHE_DIR")
    shared_global_tmp = tempfile.TemporaryDirectory(prefix="bench_ver_gcache_")
    if not prev_global_cache:
        os.environ["BENCH_GLOBAL_CACHE_DIR"] = shared_global_tmp.name
    try:
        return _run_verification_inner(
            langs=langs,
            backends=backends,
            tasks=tasks,
            tracks=tracks,
            profiles=profiles,
            active_tiers=active_tiers,
            fuzz_seed=fuzz_seed,
            fuzz_count=fuzz_count,
            scale_n=scale_n,
            mem_max=mem_max,
            timeout_s=timeout_s,
            strict_strace=strict_strace,
            jobs=jobs,
        )
    finally:
        if prev_global_cache is None:
            os.environ.pop("BENCH_GLOBAL_CACHE_DIR", None)
        else:
            os.environ["BENCH_GLOBAL_CACHE_DIR"] = prev_global_cache
        shared_global_tmp.cleanup()


def _run_verification_inner(
    *,
    langs: list[str] | None,
    backends: list[str] | None,
    tasks: list[str] | None,
    tracks: list[str] | None,
    profiles: list[str] | None,
    active_tiers: set[int],
    fuzz_seed: int,
    fuzz_count: int,
    scale_n: int,
    mem_max: str,
    timeout_s: int,
    strict_strace: bool,
    jobs: int = 1,
) -> dict[str, Any]:
    all_langs = schema.load_all_langs()
    all_tasks = schema.load_all_tasks()
    impls = schema.discover_impls(langs=langs, tasks=tasks, tracks=tracks)
    disp_bin = schema.resolve_disp_binary() if not langs or "disp" in langs else None
    max_workers = max(1, int(jobs))

    cache_lock = threading.Lock()
    key_locks: dict[Any, threading.Lock] = {}

    def _get_key_lock(key: Any) -> threading.Lock:
        with cache_lock:
            lk = key_locks.get(key)
            if lk is None:
                lk = threading.Lock()
                key_locks[key] = lk
            return lk

    # Cache oracle vectors per task so each oracle runs once per split.
    oracle_cache: dict[tuple[str, str], list[dict[str, Any]]] = {}

    def get_vectors(task_spec: schema.TaskSpec, split: str) -> list[dict[str, Any]]:
        ck = (task_spec.id, split)
        with cache_lock:
            if ck in oracle_cache:
                return oracle_cache[ck]
        with _get_key_lock(("vec", ck)):
            with cache_lock:
                if ck in oracle_cache:
                    return oracle_cache[ck]
            vecs = invoke_oracle_vectors(
                task_spec.oracle_path, split, seed=fuzz_seed, count=fuzz_count
            )
            with cache_lock:
                oracle_cache[ck] = vecs
            return vecs

    # Cache generated stdin streams per (generator_task, arg).
    stdin_cache: dict[tuple[str, str], bytes] = {}

    def get_generated_stdin(gen_task_id: str, gen_arg: str) -> bytes:
        ck = (gen_task_id, gen_arg)
        with cache_lock:
            if ck in stdin_cache:
                return stdin_cache[ck]
        gen_task = all_tasks.get(gen_task_id)
        if gen_task is None:
            raise RuntimeError(f"unknown stdin_generator task: {gen_task_id!r}")
        with _get_key_lock(("stdin", ck)):
            with cache_lock:
                if ck in stdin_cache:
                    return stdin_cache[ck]
            data = invoke_oracle_run(gen_task.oracle_path, gen_arg)
            with cache_lock:
                stdin_cache[ck] = data
            return data

    # Cache oracle scaling outputs per (task, arg).
    scaling_oracle_cache: dict[tuple[str, str], bytes] = {}

    def get_scaling_expected(task_spec: schema.TaskSpec, arg: str) -> tuple[str, bytes, bytes]:
        if task_spec.stdin_generator:
            gen_stdin = get_generated_stdin(task_spec.stdin_generator, arg)
            run_arg = ""
        else:
            gen_stdin = b""
            run_arg = arg
        ck = (task_spec.id, arg)
        with cache_lock:
            if ck in scaling_oracle_cache:
                return run_arg, gen_stdin, scaling_oracle_cache[ck]
        with _get_key_lock(("scale", ck)):
            with cache_lock:
                if ck in scaling_oracle_cache:
                    return run_arg, gen_stdin, scaling_oracle_cache[ck]
            exp = invoke_oracle_run(task_spec.oracle_path, run_arg, stdin_bytes=gen_stdin)
            with cache_lock:
                scaling_oracle_cache[ck] = exp
            return run_arg, gen_stdin, exp

    # Probe available backends once.
    available_backends: dict[tuple[str, str], dict[str, Any] | None] = {}
    for l_id, l_spec in all_langs.items():
        if langs and l_id not in langs:
            continue
        for b_id, b_spec in l_spec.backends.items():
            if backends and b_id not in backends:
                continue
            available_backends[(l_id, b_id)] = schema.probe_backend(l_spec, b_spec)

    work_items: list[tuple[schema.ImplSpec, schema.LangSpec, schema.TaskSpec, str, schema.BackendSpec]] = []
    for impl in impls:
        lang = all_langs.get(impl.lang)
        task = all_tasks.get(impl.task)
        if lang is None or task is None or task.kind == "compile-stress":
            continue
        for b_id, b_spec in lang.backends.items():
            if backends and b_id not in backends:
                continue
            if not schema.backend_matches_impl(b_spec, impl):
                continue
            if available_backends.get((lang.id, b_id)) is None:
                continue
            work_items.append((impl, lang, task, b_id, b_spec))

    def _verify_impl_backend(
        item: tuple[schema.ImplSpec, schema.LangSpec, schema.TaskSpec, str, schema.BackendSpec],
    ) -> tuple[list[dict[str, Any]], list[tuple[str, int, str, str]], dict[str, Any] | None]:
        impl, lang, task, b_id, b_spec = item
        local_results: list[dict[str, Any]] = []
        local_fuzz: list[tuple[str, int, str, str]] = []
        local_t4: dict[str, Any] | None = None

        # Determine profiles to verify for Tiers 0..3.
        sel_profiles: list[schema.ProfileSpec] = []
        for p_name, p_spec in b_spec.profiles.items():
            if profiles and p_name not in profiles:
                continue
            if impl.profiles and p_name not in impl.profiles:
                continue
            if p_spec.kind == "check":
                continue
            if p_spec.requires_verified_source and not impl.is_verified_source:
                continue
            if not profiles and p_spec.unsafe and impl.track != "tuned":
                continue
            sel_profiles.append(p_spec)
        if not profiles:
            # Default to a single primary runnable profile for Tiers 0..3 (Tier 4 tests all profiles).
            preferred = ["opt", "dev", "max", "verified"]
            chosen = None
            for pn in preferred:
                for ps in sel_profiles:
                    if ps.name == pn:
                        chosen = ps
                        break
                if chosen:
                    break
            sel_profiles = [chosen] if chosen else sel_profiles[:1]

        for p_spec in sel_profiles:
            cid = schema.make_cell_id(task.id, lang.id, b_id, p_spec.name, impl.track, impl.variant)
            entry: dict[str, Any] = {
                "cell_id": cid,
                "task": task.id,
                "lang": lang.id,
                "backend": b_id,
                "profile": p_spec.name,
                "track": impl.track,
                **({"variant": impl.variant} if impl.variant else {}),
                "tiers": {},
                "warnings": [],
                "passed": True,
            }

            with tempfile.TemporaryDirectory(prefix=f"bench_ver_{task.id}_{lang.id}_") as td:
                work_dir = Path(td)
                # Tier 0 static policy before build.
                t0_errors: list[str] = []
                t0_warnings: list[str] = []
                if 0 in active_tiers:
                    t0_errors.extend(check_static_policy(lang, impl, p_spec))

                ok_build, out_path, run_cmd, run_env, build_err = build_impl(
                    lang,
                    b_spec,
                    p_spec,
                    impl,
                    work_dir,
                    disp_bin=disp_bin,
                    mem_max=mem_max,
                    timeout_s=timeout_s,
                )
                if not ok_build:
                    entry["passed"] = False
                    entry["build_error"] = build_err
                    if 0 in active_tiers and t0_errors:
                        entry["tiers"]["0"] = {"passed": False, "errors": t0_errors}
                    local_results.append(entry)
                    continue

                if 0 in active_tiers:
                    allowed_libs = (
                        lang.policy.allowed_shared_libs_strict
                        if impl.track in ("strict-algo", "verified")
                        else (
                            lang.policy.allowed_shared_libs_idiomatic
                            if impl.track == "idiomatic-safe"
                            else []
                        )
                    )
                    elf_errs, elf_warns = check_elf_needed(out_path, allowed_libs)
                    t0_errors.extend(elf_errs)
                    t0_warnings.extend(elf_warns)

                    pub_vecs = get_vectors(task, "public")
                    if pub_vecs:
                        p_arg, p_stdin, _, _ = _decode_vector(pub_vecs[0])
                        st_errs, st_warns = check_strace_vector(
                            run_cmd,
                            p_arg,
                            p_stdin,
                            cwd=work_dir,
                            mem_max=mem_max,
                            timeout_s=timeout_s,
                            extra_env=run_env,
                            strict_strace=strict_strace,
                            allow_loopback=task.allow_loopback_sockets,
                        )
                        t0_errors.extend(st_errs)
                        t0_warnings.extend(st_warns)

                    entry["tiers"]["0"] = {
                        "passed": len(t0_errors) == 0,
                        "errors": t0_errors,
                        "warnings": t0_warnings,
                    }
                    entry["warnings"].extend(t0_warnings)
                    if t0_errors:
                        entry["passed"] = False

                # Tier 1: Canonical & Public Parity + smoke expected_sha256.
                if 1 in active_tiers:
                    t1_errors: list[str] = []
                    pub_vecs = get_vectors(task, "public")
                    checked_count = 0
                    for v in pub_vecs:
                        arg, stdin_b, exp_sha, exp_b = _decode_vector(v)
                        ok, out_b, err = execute_vector(
                            run_cmd, arg, stdin_b, cwd=work_dir, mem_max=mem_max, timeout_s=timeout_s, extra_env=run_env
                        )
                        checked_count += 1
                        if not ok:
                            t1_errors.append(f"public({v.get('desc', arg)}): {err}")
                            continue
                        matched, msg = compare_output(out_b, exp_sha, exp_b, task.compare_mode, task.float_rtol)
                        if not matched:
                            t1_errors.append(f"public({v.get('desc', arg)}): {msg}")

                    smoke = task.workloads.get("smoke")
                    if smoke and smoke.expected_sha256:
                        if smoke.stdin_file:
                            s_stdin = (task.root_dir / smoke.stdin_file).read_bytes()
                        elif smoke.stdin_generator and smoke.stdin_arg:
                            s_stdin = get_generated_stdin(smoke.stdin_generator, smoke.stdin_arg)
                        else:
                            s_stdin = b""
                        ok, out_b, err = execute_vector(
                            run_cmd, smoke.arg, s_stdin, cwd=work_dir, mem_max=mem_max, timeout_s=timeout_s, extra_env=run_env
                        )
                        checked_count += 1
                        if not ok:
                            t1_errors.append(f"smoke(arg={smoke.arg!r}): {err}")
                        else:
                            matched, msg = compare_output(
                                out_b, smoke.expected_sha256, None, "exact", task.float_rtol
                            )
                            if not matched:
                                t1_errors.append(f"smoke(arg={smoke.arg!r}): {msg}")

                    entry["tiers"]["1"] = {
                        "passed": len(t1_errors) == 0,
                        "vectors_checked": checked_count,
                        "errors": t1_errors,
                    }
                    if t1_errors:
                        entry["passed"] = False

                # Tier 2: Holdout Edge Cases.
                if 2 in active_tiers:
                    t2_errors: list[str] = []
                    hold_vecs = get_vectors(task, "holdout")
                    for v in hold_vecs:
                        arg, stdin_b, exp_sha, exp_b = _decode_vector(v)
                        ok, out_b, err = execute_vector(
                            run_cmd, arg, stdin_b, cwd=work_dir, mem_max=mem_max, timeout_s=timeout_s, extra_env=run_env
                        )
                        if not ok:
                            t2_errors.append(f"holdout({v.get('desc', arg)}): {err}")
                            continue
                        matched, msg = compare_output(out_b, exp_sha, exp_b, task.compare_mode, task.float_rtol)
                        if not matched:
                            t2_errors.append(f"holdout({v.get('desc', arg)}): {msg}")
                    entry["tiers"]["2"] = {
                        "passed": len(t2_errors) == 0,
                        "vectors_checked": len(hold_vecs),
                        "errors": t2_errors,
                    }
                    if t2_errors:
                        entry["passed"] = False

                # Tier 3: Seeded Differential Fuzzing.
                if 3 in active_tiers:
                    t3_errors: list[str] = []
                    fuzz_vecs = get_vectors(task, "fuzz")
                    for idx, v in enumerate(fuzz_vecs):
                        arg, stdin_b, exp_sha, exp_b = _decode_vector(v)
                        ok, out_b, err = execute_vector(
                            run_cmd, arg, stdin_b, cwd=work_dir, mem_max=mem_max, timeout_s=timeout_s, extra_env=run_env
                        )
                        if not ok:
                            t3_errors.append(f"fuzz[{idx}]({v.get('desc', arg)}): {err}")
                            continue
                        local_fuzz.append((task.id, idx, cid, schema.sha256_bytes(out_b)))
                        matched, msg = compare_output(out_b, exp_sha, exp_b, task.compare_mode, task.float_rtol)
                        if not matched:
                            t3_errors.append(f"fuzz[{idx}]({v.get('desc', arg)}): {msg}")
                    entry["tiers"]["3"] = {
                        "passed": len(t3_errors) == 0,
                        "vectors_checked": len(fuzz_vecs),
                        "errors": t3_errors,
                    }
                    if t3_errors:
                        entry["passed"] = False

                # Tier 5: Dynamic Sanitizer & UB Audit (ASan+UBSan / ReleaseSafe).
                if 5 in active_tiers:
                    san_dir = work_dir / "san"
                    san_dir.mkdir(parents=True, exist_ok=True)
                    applicable, san_ok, _, san_rcmd, san_renv, san_err = build_sanitizer_impl(
                        lang,
                        b_spec,
                        p_spec,
                        impl,
                        san_dir,
                        disp_bin=disp_bin,
                        mem_max=mem_max,
                        timeout_s=timeout_s,
                    )
                    if not applicable:
                        entry["tiers"]["5"] = {
                            "applicable": False,
                            "passed": True,
                            "vectors_checked": 0,
                            "findings": [],
                            "errors": [],
                        }
                    elif not san_ok:
                        entry["tiers"]["5"] = {
                            "applicable": True,
                            "passed": False,
                            "vectors_checked": 0,
                            "findings": [san_err],
                            "errors": [san_err],
                        }
                        entry["passed"] = False
                    else:
                        t5_errors: list[str] = []
                        t5_findings: list[str] = []
                        san_vecs = (
                            list(get_vectors(task, "public"))[:4]
                            + list(get_vectors(task, "holdout"))[:4]
                            + list(get_vectors(task, "fuzz"))[:4]
                        )
                        for si, v in enumerate(san_vecs):
                            arg, stdin_b, exp_sha, exp_b = _decode_vector(v)
                            ok, out_b, err = execute_vector(
                                san_rcmd, arg, stdin_b, cwd=san_dir, mem_max=mem_max, timeout_s=timeout_s, extra_env=san_renv
                            )
                            if not ok:
                                msg = f"san[{si}]({v.get('desc', arg)}): {err}"
                                t5_errors.append(msg)
                                t5_findings.append(msg)
                                continue
                            matched, msg = compare_output(out_b, exp_sha, exp_b, task.compare_mode, task.float_rtol)
                            if not matched:
                                t5_errors.append(f"san[{si}]({v.get('desc', arg)}): {msg}")
                        entry["tiers"]["5"] = {
                            "applicable": True,
                            "passed": len(t5_errors) == 0,
                            "vectors_checked": len(san_vecs),
                            "findings": t5_findings,
                            "errors": t5_errors,
                        }
                        if t5_errors:
                            entry["passed"] = False

            local_results.append(entry)

        # Tier 4: Cross-Profile Equivalence & Anti-Shortcut Scaling per (task, lang, backend, track).
        if 4 in active_tiers:
            t4_profiles = [
                p
                for pn in TIER4_PROFILES
                if (p := b_spec.profiles.get(pn)) is not None
                and p.kind != "check"
                and (not p.requires_verified_source or impl.is_verified_source)
                and (not profiles or pn in profiles)
            ]
            if t4_profiles:
                t4_errors: list[str] = []
                pub_vecs = get_vectors(task, "public")
                scaling_args = task.scaling_args or ([task.default_arg] if task.default_arg else [])
                profile_hashes: dict[str, dict[str, str]] = {}  # input_key -> {profile: sha}
                valid_scaling_hashes: set[str] = set()

                for ps in t4_profiles:
                    with tempfile.TemporaryDirectory(prefix=f"bench_t4_{task.id}_{ps.name}_") as td4:
                        w4 = Path(td4)
                        ok_b, _, rcmd4, renv4, berr = build_impl(
                            lang,
                            b_spec,
                            ps,
                            impl,
                            w4,
                            disp_bin=disp_bin,
                            mem_max=mem_max,
                            timeout_s=timeout_s,
                        )
                        if not ok_b:
                            t4_errors.append(f"profile={ps.name} build failed: {berr}")
                            continue

                        for vi, v in enumerate(pub_vecs):
                            arg, stdin_b, exp_sha, exp_b = _decode_vector(v)
                            ok, out_b, err = execute_vector(
                                rcmd4, arg, stdin_b, cwd=w4, mem_max=mem_max, timeout_s=timeout_s, extra_env=renv4
                            )
                            if not ok:
                                t4_errors.append(f"profile={ps.name} public[{vi}]: {err}")
                                continue
                            profile_hashes.setdefault(f"public:{vi}:{arg}", {})[ps.name] = schema.sha256_bytes(out_b)
                            matched, msg = compare_output(out_b, exp_sha, exp_b, task.compare_mode, task.float_rtol)
                            if not matched:
                                t4_errors.append(f"profile={ps.name} public[{vi}]: {msg}")

                        for s_arg in scaling_args:
                            run_arg, s_stdin, exp_b = get_scaling_expected(task, s_arg)
                            exp_sha = schema.sha256_bytes(exp_b)
                            ok, out_b, err = execute_vector(
                                rcmd4, run_arg, s_stdin, cwd=w4, mem_max=mem_max, timeout_s=timeout_s, extra_env=renv4
                            )
                            if not ok:
                                t4_errors.append(f"profile={ps.name} scale({s_arg!r}): {err}")
                                continue
                            out_sha = schema.sha256_bytes(out_b)
                            profile_hashes.setdefault(f"scale:{s_arg}", {})[ps.name] = out_sha
                            matched, msg = compare_output(out_b, exp_sha, exp_b, task.compare_mode, task.float_rtol)
                            if not matched:
                                t4_errors.append(f"profile={ps.name} scale({s_arg!r}): {msg}")
                            else:
                                valid_scaling_hashes.add(out_sha)

                # Assert identical SHA-256 across all built profiles on every input.
                for inp_key, pmap in profile_hashes.items():
                    distinct = set(pmap.values())
                    if len(distinct) > 1:
                        t4_errors.append(f"cross-profile mismatch on {inp_key}: {pmap}")

                if scaling_args and len(valid_scaling_hashes) < task.min_output_distinct:
                    t4_errors.append(
                        f"anti-shortcut check failed: {len(valid_scaling_hashes)} distinct valid outputs "
                        f"< min_output_distinct={task.min_output_distinct}"
                    )

                local_t4 = {
                    "task": task.id,
                    "lang": lang.id,
                    "backend": b_id,
                    "track": impl.track,
                    "profiles_checked": [p.name for p in t4_profiles],
                    "distinct_scaling_outputs": len(valid_scaling_hashes),
                    "passed": len(t4_errors) == 0,
                    "errors": t4_errors,
                }

        return local_results, local_fuzz, local_t4

    results: list[dict[str, Any]] = []
    # Cross-impl fuzz hashes: task -> vector_idx -> {cell_id: sha256}
    fuzz_hashes: dict[str, dict[int, dict[str, str]]] = defaultdict(lambda: defaultdict(dict))
    tier4_reports: list[dict[str, Any]] = []

    if max_workers > 1 and len(work_items) > 1:
        with concurrent.futures.ThreadPoolExecutor(max_workers=max_workers) as pool:
            item_outcomes = list(pool.map(_verify_impl_backend, work_items))
    else:
        item_outcomes = [_verify_impl_backend(item) for item in work_items]

    for local_res, local_fuzz, local_t4 in item_outcomes:
        results.extend(local_res)
        for tid, v_idx, cid, sha in local_fuzz:
            fuzz_hashes[tid][v_idx][cid] = sha
        if local_t4 is not None:
            tier4_reports.append(local_t4)

    results.sort(key=lambda r: (r["task"], r["lang"], r["backend"], r["track"], r["profile"]))
    tier4_reports.sort(key=lambda r: (r["task"], r["lang"], r["backend"], r["track"], r.get("profile", "")))

    # Tier 3 cross-implementation differential agreement check.
    diff_fuzz_report: dict[str, Any] = {}
    if 3 in active_tiers:
        for task_id, vec_map in sorted(fuzz_hashes.items()):
            task_spec = all_tasks.get(task_id)
            mismatches: list[dict[str, Any]] = []
            for v_idx, cell_map in sorted(vec_map.items()):
                ordered_cell_map = dict(sorted(cell_map.items()))
                unique_hashes = set(ordered_cell_map.values())
                if len(unique_hashes) > 1 and (task_spec is None or task_spec.compare_mode == "exact"):
                    mismatches.append({"vector_index": v_idx, "cell_hashes": ordered_cell_map})
            diff_fuzz_report[task_id] = {
                "passed": len(mismatches) == 0,
                "n_vectors": len(vec_map),
                "mismatches": mismatches,
            }

    # Compile-stress emitter verification (scale_funcs, scale_generics, scale_types, ...).
    scale_reports: list[dict[str, Any]] = []
    stress_tasks = [
        t_spec
        for _, t_spec in sorted(all_tasks.items())
        if t_spec.kind == "compile-stress" and (tasks is None or t_spec.id in tasks)
    ]
    if stress_tasks:
        scale_items: list[tuple[schema.TaskSpec, schema.LangSpec, schema.BackendSpec, schema.ProfileSpec]] = []
        for s_task in stress_tasks:
            for l_id, l_spec in sorted(all_langs.items()):
                if langs and l_id not in langs:
                    continue
                if l_spec.emitter_for(s_task.id) is None:
                    continue
                for b_id, b_spec in sorted(l_spec.backends.items()):
                    if backends and b_id not in backends:
                        continue
                    if b_spec.opt_in and not (backends and b_id in backends):
                        continue
                    if available_backends.get((l_id, b_id)) is None:
                        continue
                    # Pick dev profile (fastest compile) or first runnable profile.
                    p_spec = None
                    for pn in (profiles or ["dev", "opt", "max"]):
                        cand = b_spec.profiles.get(pn)
                        if cand and cand.kind != "check":
                            p_spec = cand
                            break
                    if p_spec is None:
                        continue
                    scale_items.append((s_task, l_spec, b_spec, p_spec))

        def _run_scale_item(
            s_item: tuple[schema.TaskSpec, schema.LangSpec, schema.BackendSpec, schema.ProfileSpec],
        ) -> dict[str, Any]:
            s_task, l_spec, b_spec, p_spec = s_item
            return verify_scale_funcs_emitter(
                l_spec,
                b_spec,
                p_spec,
                s_task,
                scale_n=scale_n,
                disp_bin=disp_bin,
                mem_max=mem_max,
                timeout_s=timeout_s,
            )

        if max_workers > 1 and len(scale_items) > 1:
            with concurrent.futures.ThreadPoolExecutor(max_workers=max_workers) as pool:
                scale_reports = list(pool.map(_run_scale_item, scale_items))
        else:
            scale_reports = [_run_scale_item(s_item) for s_item in scale_items]

    scale_reports.sort(
        key=lambda r: (r.get("task", "scale_funcs"), r["lang"], r["backend"], r.get("track", ""), r["profile"])
    )

    all_passed = (
        all(r["passed"] for r in results)
        and all(t4["passed"] for t4 in tier4_reports)
        and all(df["passed"] for df in diff_fuzz_report.values())
        and all(sr["passed"] for sr in scale_reports)
    )

    return {
        "tiers": sorted(active_tiers),
        "fuzz_seed": fuzz_seed,
        "fuzz_count": fuzz_count,
        "scale_n": scale_n,
        "all_passed": all_passed,
        "results": results,
        "differential_fuzz": diff_fuzz_report,
        "tier4_profile_equiv": tier4_reports,
        "scale_funcs_emitter": scale_reports,
    }


def format_report(report: dict[str, Any]) -> str:
    lines: list[str] = []
    hdr = f"{'CELL':46} {'T0':>4} {'T1':>4} {'T2':>4} {'T3':>4} {'T5':>4} {'STATUS':>8}"
    lines.append(hdr)
    lines.append("-" * len(hdr))
    for r in report["results"]:
        def _st(t: str) -> str:
            if t not in r["tiers"]:
                return "-"
            td = r["tiers"][t]
            if td.get("applicable") is False:
                return "n/a"
            return "PASS" if td["passed"] else "FAIL"

        status = "PASS" if r["passed"] else "FAIL"
        lines.append(
            f"{r['cell_id'][:46]:46} {_st('0'):>4} {_st('1'):>4} {_st('2'):>4} {_st('3'):>4} {_st('5'):>4} {status:>8}"
        )
        if r.get("build_error"):
            lines.append(f"  build_error: {r['build_error']}")
        for t, td in r["tiers"].items():
            for err in td.get("errors", [])[:4]:
                lines.append(f"  [T{t} FAIL] {err}")
            for warn in td.get("warnings", [])[:2]:
                lines.append(f"  [T{t} WARN] {warn}")

    if report["differential_fuzz"]:
        lines.append("\nDifferential Fuzz Agreement (Tier 3):")
        for tid, df in report["differential_fuzz"].items():
            st = "PASS" if df["passed"] else "FAIL"
            lines.append(f"  {tid:20} vectors={df['n_vectors']:3d}  {st}")
            for mm in df["mismatches"][:3]:
                lines.append(f"    vec[{mm['vector_index']}]: {mm['cell_hashes']}")

    if report["tier4_profile_equiv"]:
        lines.append("\nCross-Profile Equivalence & Anti-Shortcut Scaling (Tier 4):")
        for t4 in report["tier4_profile_equiv"]:
            st = "PASS" if t4["passed"] else "FAIL"
            profs = ",".join(t4["profiles_checked"])
            lines.append(
                f"  {t4['task']}:{t4['lang']}:{t4['backend']}:{t4['track']} "
                f"profiles=[{profs}] distinct={t4['distinct_scaling_outputs']}  {st}"
            )
            for err in t4["errors"][:4]:
                lines.append(f"    [T4 FAIL] {err}")

    if report["scale_funcs_emitter"]:
        lines.append("\nCompile-Stress Emitter Verification:")
        for sr in report["scale_funcs_emitter"]:
            st = "PASS" if sr["passed"] else "FAIL"
            edits = " ".join(
                f"{k}={'OK' if v.get('passed') else 'FAIL'}" for k, v in sr["edits"].items()
            )
            stask = sr.get("task", "scale_funcs")
            lines.append(f"  {stask}:{sr['lang']}:{sr['backend']}:{sr['profile']} (N={sr['scale_n']})  {edits}  {st}")
            for err in sr["errors"][:4]:
                lines.append(f"    [FAIL] {err}")

    lines.append(f"\nOVERALL: {'PASS' if report['all_passed'] else 'FAIL'}")
    return "\n".join(lines)


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description="Zero-trust 4-tier benchmark verification CLI.")
    ap.add_argument("--langs", help="Comma-separated language IDs")
    ap.add_argument("--backends", help="Comma-separated backend IDs")
    ap.add_argument("--tasks", help="Comma-separated task IDs")
    ap.add_argument("--tracks", help="Comma-separated tracks")
    ap.add_argument("--profiles", help="Comma-separated profiles")
    ap.add_argument("--tiers", default="0,1,2,3,4", help="Comma-separated tiers to run (0..5; 5=ASan+UBSan, default: 0,1,2,3,4)")
    ap.add_argument("--sanitizers", action="store_true", help="Include Tier 5 dynamic ASan+UBSan/ReleaseSafe UB audit")
    ap.add_argument("--fuzz-seed", type=int, default=42)
    ap.add_argument("--fuzz-count", type=int, default=12)
    ap.add_argument("--scale-n", type=int, default=64)
    ap.add_argument("--mem-max", default="2G")
    ap.add_argument("--timeout", type=int, default=60)
    ap.add_argument("--json", dest="json_path", type=Path, help="Write JSON report to path")
    ap.add_argument("--strict-strace", action="store_true", help="Fail Tier 0 if strace/ptrace is unavailable")
    ap.add_argument("-j", "--jobs", type=int, default=1, help="Number of parallel verification workers (default: 1)")
    args = ap.parse_args(argv)

    tiers = {int(x.strip()) for x in args.tiers.split(",") if x.strip()}
    if args.sanitizers:
        tiers.add(5)
    report = run_verification(
        langs=parse_csv_arg(args.langs),
        backends=parse_csv_arg(args.backends),
        tasks=parse_csv_arg(args.tasks),
        tracks=parse_csv_arg(args.tracks),
        profiles=parse_csv_arg(args.profiles),
        tiers=tiers,
        fuzz_seed=args.fuzz_seed,
        fuzz_count=args.fuzz_count,
        scale_n=args.scale_n,
        mem_max=args.mem_max,
        timeout_s=args.timeout,
        strict_strace=args.strict_strace,
        jobs=args.jobs,
    )
    print(format_report(report))
    if args.json_path:
        args.json_path.parent.mkdir(parents=True, exist_ok=True)
        args.json_path.write_text(json.dumps(report, indent=2) + "\n")
    return 0 if report["all_passed"] else 1


if __name__ == "__main__":
    raise SystemExit(main())
