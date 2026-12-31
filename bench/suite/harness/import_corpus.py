#!/usr/bin/env python
"""Automated upstream corpus importer for multi-variant `tuned` benchmark implementations.

Imports Pareto-diverse, oracle-verified submissions from:
  - Debian Computer Language Benchmarks Game (`benchmarksgame`, 3-Clause BSD)
  - Programming Language Benchmarks (`hanabi1224/Programming-Language-Benchmarks`, MIT)

Every candidate is compiled and verified against our local task `oracle.py` (public + smoke +
holdout vectors) before being written to `bench/suite/impls/<lang>/<task>/tuned/<variant>/`.
Broken, bitrotted, or external-crate-dependent candidates are skipped cleanly.
"""

from __future__ import annotations

import argparse
from collections import defaultdict
import concurrent.futures
from dataclasses import dataclass, field
import gzip
import hashlib
import html
import json
import os
from pathlib import Path
import re
import shutil
import subprocess
import sys
import tempfile
import time
from typing import Any

if __package__ in (None, ""):
    _HARNESS_DIR = Path(__file__).resolve().parent
    if str(_HARNESS_DIR) not in sys.path:
        sys.path.insert(0, str(_HARNESS_DIR))
    import schema  # type: ignore[import-not-found]
    import verify  # type: ignore[import-not-found]
else:
    from . import schema, verify

CLBG_URL = "https://salsa.debian.org/benchmarksgame-team/benchmarksgame.git"
PLB_URL = "https://github.com/hanabi1224/Programming-Language-Benchmarks.git"

CLBG_TASKS = {
    "binarytrees": "binarytrees",
    "fannkuchredux": "fannkuchredux",
    "fasta": "fasta",
    "knucleotide": "knucleotide",
    "mandelbrot": "mandelbrot",
    "nbody": "nbody",
    "pidigits": "pidigits",
    "regexredux": "regexredux",
    "revcomp": "revcomp",
    "spectralnorm": "spectralnorm",
}

PLB_TASKS = {
    "binarytrees": "binarytrees",
    "fannkuch-redux": "fannkuchredux",
    "fasta": "fasta",
    "knucleotide": "knucleotide",
    "mandelbrot": "mandelbrot",
    "nbody": "nbody",
    "pidigits": "pidigits",
    "regex-redux": "regexredux",
    "spectral-norm": "spectralnorm",
    "coro-prime-sieve": "coro",
    "helloworld": "helloworld",
    "lru": "lru",
    "merkletrees": "merkletrees",
    "json-serde": "json_serde",
}

# Map CLBG program compiler prefix -> (lang_id, backends, extension).
CLBG_LANG_MAP: dict[str, tuple[str, list[str], str]] = {
    "gcc": ("c", ["gcc"], ".c"),
    "clang": ("c", ["clang"], ".c"),
    "gpp": ("cpp", ["gpp", "clangpp"], ".cpp"),
    "rust": ("rust", ["rustc"], ".rs"),
    "go": ("go", ["go"], ".go"),
    "ocaml": ("ocaml", ["ocamlopt"], ".ml"),
    "node": ("node", ["node"], ".js"),
    "python3": ("python", ["cpython", "pypy"], ".py"),
    "javavm": ("java", ["jdk"], ".java"),
    "csharpcore": ("csharp", ["dotnet"], ".cs"),
    "csharpaot": ("csharp", ["dotnet"], ".cs"),
    "ruby": ("ruby", ["ruby"], ".rb"),
    "ghc": ("haskell", ["ghc"], ".hs"),
    "julia": ("julia", ["julia"], ".jl"),
    "lua": ("lua", ["luajit", "lua"], ".lua"),
}

# Map PLB file extension -> (lang_id, default_backends).
PLB_EXT_MAP: dict[str, tuple[str, list[str]]] = {
    ".c": ("c", ["gcc", "clang"]),
    ".cpp": ("cpp", ["gpp", "clangpp"]),
    ".rs": ("rust", ["rustc"]),
    ".zig": ("zig", ["zig"]),
    ".d": ("d", ["ldc2", "dmd"]),
    ".go": ("go", ["go"]),
    ".ml": ("ocaml", ["ocamlopt"]),
    ".js": ("node", ["node"]),
    ".py": ("python", ["cpython", "pypy"]),
    ".java": ("java", ["jdk"]),
    ".cs": ("csharp", ["dotnet"]),
    ".rb": ("ruby", ["ruby"]),
    ".hs": ("haskell", ["ghc"]),
    ".jl": ("julia", ["julia"]),
    ".lua": ("lua", ["luajit", "lua"]),
}

PRE_RE = re.compile(r"<pre>(.*?)</pre>", re.DOTALL | re.IGNORECASE)
TAG_RE = re.compile(r"<[^>]+>")

# Safe allowlist of compiler/linker flags we extract from CLBG MAKE logs for C/C++ tuned builds.
SAFE_CC_FLAGS = {
    "-fopenmp",
    "-pthread",
    "-lpthread",
    "-lgmp",
    "-lpcre2-8",
    "-march=native",
    "-funroll-loops",
    "-fomit-frame-pointer",
    "-O3",
    "-lm",
}

UNSUPPORTED_SOURCE_MARKERS = (
    "apr_pools.h",
    "apr_hash.h",
    "glib.h",
    "khash.h",
    "tbb/",
    "boost/",
    "extern crate ",
    "use rayon",
    "use num_cpus",
    "use bumpalo",
    "use typed_arena",
    "use regex::",
    "use pcre2::",
    "use num_bigint",
    "use rug::",
    "use hashbrown",
    "use indexmap",
    "use fxhash",
    "use futures",
    "use tokio",
    "use async_std",
    "use crossbeam",
    "use serde",
    "open Domainslib",
    "open Pcre",
    "open Z",
)


@dataclass
class Candidate:
    source_corpus: str  # "clbg" | "plb"
    variant: str
    lang: str
    task: str
    ext: str
    code: str
    backends: list[str]
    extra_flags: list[str] = field(default_factory=list)
    badges: list[str] = field(default_factory=list)
    code_sha256: str = ""
    gz_bytes: int = 0
    origin_ref: str = ""


def _gz_len(text: str) -> int:
    return len(gzip.compress(text.encode("utf-8"), compresslevel=9, mtime=0))


def detect_badges(lang: str, code: str, extra_flags: list[str]) -> list[str]:
    """Conservatively detect honest optimization badges from source & flags."""
    badges: set[str] = set()
    flags_str = " ".join(extra_flags)

    # Parallelism
    if (
        "-fopenmp" in extra_flags
        or "-pthread" in extra_flags
        or "-lpthread" in extra_flags
        or re.search(
            r"\b(omp\.h|pthread_create|std::thread|worker_threads|std\.parallelism|FiberScheduler|spawnLinked|Task\.Run|Parallel\.For|multiprocessing|Thread\.new|Threads\.@threads|forkIO|parMap)\b",
            code,
        )
        or (lang == "go" and re.search(r"\bgo\s+(?:func\b|[A-Za-z_])", code))
        or (lang == "ocaml" and re.search(r"\b(?:Domain|Thread)\.", code))
        or (lang == "d" and re.search(r"\b(?:new\s+Generator|core\.thread|std\.concurrency)\b", code))
    ):
        badges.add("par")

    # SIMD
    if re.search(
        r"\b(immintrin|x86intrin|xmmintrin|emmintrin|pmmintrin|tmmintrin|smmintrin|arm_neon|vector_size|__m128|__m256|__v2df|__v4df|std::arch|std::simd|core\.simd|@Vector|Vector128|Vector256|Avx|Sse2)\b",
        code,
    ):
        badges.add("simd")

    # Unsafe / raw FFI / inline asm
    if (
        (lang in ("rust", "csharp", "go", "d") and re.search(r"\bunsafe\b", code))
        or re.search(r"\b(__asm__|asm!|Obj\.magic|unsafe_get|unsafe_set|unsafe_blit)\b", code)
        or (lang == "rust" and re.search(r'extern\s+"C"', code))
        or (lang == "ocaml" and re.search(r"\bexternal\s+", code))
        or (lang == "c" and re.search(r"\b__asm__\b|\basm\s*\(", code))
        or (lang == "julia" and re.search(r"\bccall\s*\(|\bllvmcall\b", code))
    ):
        badges.add("unsafe")

    # External native libraries
    if "-lgmp" in flags_str or re.search(r'<gmp\.h>|libgmp|\bgmpy2\b|name\s*=\s*"gmp"', code):
        badges.add("ffi:gmp")
    if "-lpcre2-8" in flags_str or re.search(r'<pcre2\.h>|libpcre2|name\s*=\s*"pcre2|PCRE_LIB|pcre2_', code):
        badges.add("ffi:pcre2")

    return sorted(badges)


def _extract_clbg_flags(lang: str, make_log: str, code: str) -> list[str]:
    if lang not in ("c", "cpp"):
        return []
    flags: list[str] = []
    seen: set[str] = set()
    for tok in re.findall(r"-[A-Za-z0-9_=+.-]+", make_log):
        if tok in SAFE_CC_FLAGS and tok not in seen and tok not in ("-lm", "-O3"):
            seen.add(tok)
            flags.append(tok)
    if "<omp.h>" in code and "-fopenmp" not in seen:
        flags.append("-fopenmp")
        seen.add("-fopenmp")
    if "<pthread.h>" in code and "-pthread" not in seen and "-lpthread" not in seen:
        flags.append("-pthread")
        seen.add("-pthread")
    if "<gmp.h>" in code and "-lgmp" not in seen:
        flags.append("-lgmp")
        seen.add("-lgmp")
    if "<pcre2.h>" in code and "-lpcre2-8" not in seen:
        flags.append("-lpcre2-8")
        seen.add("-lpcre2-8")
    if re.search(r"immintrin|x86intrin|xmmintrin|emmintrin|__m256|__v4df", code) and "-march=native" not in seen:
        flags.append("-march=native")
        seen.add("-march=native")
    return flags


def _sanitize_slug(raw: str) -> str:
    s = re.sub(r"[^a-z0-9._-]+", "-", raw.lower()).strip("-")
    if not s or not re.match(r"^[a-z0-9]", s):
        s = "v-" + s
    return s


def _normalize_node_ext(code: str) -> str:
    # Node package defaults or ESM imports vs CommonJS require().
    if re.search(r"\bimport\s+.*\s+from\s+['\"]", code):
        return ".mjs"
    if re.search(r"\brequire\s*\(", code):
        return ".cjs"
    return ".mjs"


def collect_clbg_candidates(
    clbg_dir: Path,
    langs_filter: set[str],
    tasks_filter: set[str],
) -> list[Candidate]:
    prog_dir = clbg_dir / "public" / "program"
    if not prog_dir.is_dir():
        return []
    out: list[Candidate] = []
    for p in sorted(prog_dir.glob("*.html")):
        parts = p.stem.split("-")
        if len(parts) < 3:
            continue
        clbg_task, clbg_lang, sub_id = parts[0], parts[1], "-".join(parts[2:])
        task_id = CLBG_TASKS.get(clbg_task)
        if not task_id or task_id not in tasks_filter:
            continue
        linfo = CLBG_LANG_MAP.get(clbg_lang)
        if not linfo:
            continue
        lang_id, backends, ext = linfo
        if lang_id not in langs_filter:
            continue
        raw_html = p.read_text(encoding="utf-8", errors="replace")
        pres = PRE_RE.findall(raw_html)
        if not pres:
            continue
        code = html.unescape(TAG_RE.sub("", pres[0])).strip("\r\n") + "\n"
        make_log = html.unescape(TAG_RE.sub("", pres[1])) if len(pres) > 1 else ""
        if any(m in code for m in UNSUPPORTED_SOURCE_MARKERS):
            continue
        # Rust standalone rustc cannot compile external Cargo crates.
        if lang_id == "rust" and re.search(r"\buse\s+(?!std::|core::|alloc::|crate::|self::|super::)[a-z][a-z0-9_]*::", code):
            continue
        # Node CLBG programs sometimes require external npm packages.
        if lang_id == "node":
            ext = _normalize_node_ext(code)
            if "require('worker_threads')" in code or 'require("worker_threads")' in code:
                pass
        extra_flags = _extract_clbg_flags(lang_id, make_log, code)
        badges = detect_badges(lang_id, code, extra_flags)
        sha = hashlib.sha256(code.encode("utf-8")).hexdigest()
        variant = _sanitize_slug(f"clbg-{clbg_lang}-{sub_id}")
        out.append(
            Candidate(
                source_corpus="clbg",
                variant=variant,
                lang=lang_id,
                task=task_id,
                ext=ext,
                code=code,
                backends=list(backends),
                extra_flags=extra_flags,
                badges=badges,
                code_sha256=sha,
                gz_bytes=_gz_len(code),
                origin_ref=f"benchmarksgame:{p.name}",
            )
        )
    return out


def collect_plb_candidates(
    plb_dir: Path,
    langs_filter: set[str],
    tasks_filter: set[str],
) -> list[Candidate]:
    algo_dir = plb_dir / "bench" / "algorithm"
    if not algo_dir.is_dir():
        return []
    out: list[Candidate] = []
    for plb_task_dir in sorted(algo_dir.iterdir()):
        if not plb_task_dir.is_dir():
            continue
        task_id = PLB_TASKS.get(plb_task_dir.name)
        if not task_id or task_id not in tasks_filter:
            continue
        for p in sorted(plb_task_dir.iterdir()):
            if not p.is_file() or p.suffix not in PLB_EXT_MAP:
                continue
            lang_id, backends = PLB_EXT_MAP[p.suffix]
            if lang_id not in langs_filter:
                continue
            code = p.read_text(encoding="utf-8", errors="replace")
            if any(m in code for m in UNSUPPORTED_SOURCE_MARKERS):
                continue
            if lang_id == "rust" and re.search(
                r"\buse\s+(?!std::|core::|alloc::|crate::|self::|super::)[a-z][a-z0-9_]*::", code
            ):
                continue
            ext = _normalize_node_ext(code) if lang_id == "node" else p.suffix
            extra_flags = _extract_clbg_flags(lang_id, "", code)
            badges = detect_badges(lang_id, code, extra_flags)
            sha = hashlib.sha256(code.encode("utf-8")).hexdigest()
            variant = _sanitize_slug(f"plb-{p.stem}")
            out.append(
                Candidate(
                    source_corpus="plb",
                    variant=variant,
                    lang=lang_id,
                    task=task_id,
                    ext=ext,
                    code=code,
                    backends=list(backends),
                    extra_flags=extra_flags,
                    badges=badges,
                    code_sha256=sha,
                    gz_bytes=_gz_len(code),
                    origin_ref=f"plb:{plb_task_dir.name}/{p.name}",
                )
            )
    return out


def deduplicate_candidates(
    candidates: list[Candidate],
    existing_hashes: set[tuple[str, str, str]],
) -> list[Candidate]:
    """Merge identical sources across backends (e.g. CLBG gcc+clang) and skip duplicates of existing impls."""
    merged: dict[tuple[str, str, str], Candidate] = {}
    order: list[tuple[str, str, str]] = []
    for c in candidates:
        key = (c.lang, c.task, c.code_sha256)
        if key in existing_hashes:
            continue
        prev = merged.get(key)
        if prev is None:
            merged[key] = c
            order.append(key)
        else:
            for b in c.backends:
                if b not in prev.backends:
                    prev.backends.append(b)
            for f in c.extra_flags:
                if f not in prev.extra_flags:
                    prev.extra_flags.append(f)
            prev.badges = sorted(set(prev.badges) | set(c.badges))
    return [merged[k] for k in order]


def _source_filename(cand: Candidate) -> str:
    if cand.lang == "java":
        m = re.search(r"\bpublic\s+(?:final\s+)?class\s+([A-Za-z_][A-Za-z0-9_]*)", cand.code)
        return f"{m.group(1)}.java" if m else "Main.java"
    if cand.lang == "haskell":
        return "Main.hs"
    if cand.lang == "csharp":
        return "Program.cs"
    return f"main{cand.ext}"


def verify_candidate(
    cand: Candidate,
    *,
    lang_spec: schema.LangSpec,
    task_spec: schema.TaskSpec,
    available_backends: dict[tuple[str, str], dict[str, Any] | None],
    pub_vecs: list[dict[str, Any]],
    hold_vecs: list[dict[str, Any]],
    smoke_stdin: bytes,
    mem_max: str,
    timeout_s: int,
) -> tuple[bool, list[str], float | None, str]:
    """Compile and verify a candidate on all available declared backends.

    Returns (passed, passing_backends, smoke_ms, reason).
    """
    passing_backends: list[str] = []
    best_ms: float | None = None
    last_err = "no available backend"

    with tempfile.TemporaryDirectory(prefix=f"imp_{cand.lang}_{cand.task}_") as td:
        root = Path(td)
        src_name = _source_filename(cand)
        src_path = root / src_name
        src_path.write_text(cand.code, encoding="utf-8")
        impl = schema.ImplSpec(
            lang=cand.lang,
            task=cand.task,
            track="tuned",
            root_dir=root,
            entry=src_path,
            sources=[src_path],
            variant=cand.variant,
            badges=list(cand.badges),
            extra_flags=list(cand.extra_flags),
            backends=list(cand.backends),
            profiles=["opt"],
        )

        for b_id in cand.backends:
            b_spec = lang_spec.backends.get(b_id)
            if b_spec is None or available_backends.get((cand.lang, b_id)) is None:
                continue
            p_spec = b_spec.profiles.get("opt") or b_spec.profiles.get("dev")
            if p_spec is None:
                continue

            b_work = root / f"work_{b_id}"
            b_work.mkdir(parents=True, exist_ok=True)
            ok_b, _out_p, run_cmd, run_env, b_err = verify.build_impl(
                lang_spec,
                b_spec,
                p_spec,
                impl,
                b_work,
                disp_bin=None,
                mem_max=mem_max,
                timeout_s=timeout_s,
            )
            if not ok_b:
                last_err = f"{b_id}: {b_err}"
                continue

            # Check public + holdout vectors
            vec_ok = True
            for v in pub_vecs + hold_vecs:
                arg, stdin_b, exp_sha, exp_b = verify._decode_vector(v)
                ok_r, out_b, r_err = verify.execute_vector(
                    run_cmd, arg, stdin_b, cwd=b_work, mem_max=mem_max, timeout_s=timeout_s, extra_env=run_env
                )
                if not ok_r:
                    last_err = f"{b_id} vec({arg}): {r_err}"
                    vec_ok = False
                    break
                matched, diff_msg = verify.compare_output(out_b, exp_sha, exp_b, task_spec.compare_mode, task_spec.float_rtol)
                if not matched:
                    last_err = f"{b_id} vec({arg}): {diff_msg}"
                    vec_ok = False
                    break
            if not vec_ok:
                continue

            # Check & time smoke workload
            smoke = task_spec.workloads.get("smoke")
            smoke_ms: float | None = None
            if smoke and smoke.expected_sha256:
                t0 = time.perf_counter()
                ok_s, out_s, s_err = verify.execute_vector(
                    run_cmd, smoke.arg, smoke_stdin, cwd=b_work, mem_max=mem_max, timeout_s=timeout_s, extra_env=run_env
                )
                elapsed_ms = (time.perf_counter() - t0) * 1000.0
                if not ok_s:
                    last_err = f"{b_id} smoke: {s_err}"
                    continue
                matched, diff_msg = verify.compare_output(out_s, smoke.expected_sha256, None, "exact", task_spec.float_rtol)
                if not matched:
                    last_err = f"{b_id} smoke: {diff_msg}"
                    continue
                smoke_ms = elapsed_ms

            passing_backends.append(b_id)
            if smoke_ms is not None and (best_ms is None or smoke_ms < best_ms):
                best_ms = smoke_ms

    return (len(passing_backends) > 0), passing_backends, best_ms, last_err


def select_pareto_diverse(
    verified: list[tuple[Candidate, list[str], float]],
    max_count: int,
) -> list[tuple[Candidate, list[str], float]]:
    """Select up to max_count diverse candidates spanning (gz_bytes, smoke_ms) Pareto trade-offs."""
    if len(verified) <= max_count:
        return verified

    # 1. Compute 2D Pareto frontier minimizing (gz_bytes, smoke_ms).
    by_gz = sorted(verified, key=lambda x: (x[0].gz_bytes, x[2], x[0].variant))
    frontier: list[tuple[Candidate, list[str], float]] = []
    best_ms = float("inf")
    for item in by_gz:
        if item[2] < best_ms * 0.99:
            frontier.append(item)
            best_ms = item[2]

    chosen: list[tuple[Candidate, list[str], float]] = []
    chosen_ids: set[str] = set()

    def _add(it: tuple[Candidate, list[str], float]) -> None:
        if it[0].variant not in chosen_ids and len(chosen) < max_count:
            chosen.append(it)
            chosen_ids.add(it[0].variant)

    # Always keep smallest and fastest endpoints of the frontier first.
    if frontier:
        _add(frontier[0])
        _add(frontier[-1])
        # Spread remaining slots evenly across interior frontier points.
        interior = frontier[1:-1]
        if interior and len(chosen) < max_count:
            rem = max_count - len(chosen)
            if len(interior) <= rem:
                for it in interior:
                    _add(it)
            else:
                for k in range(rem):
                    idx = round(k * (len(interior) - 1) / max(1, rem - 1))
                    _add(interior[idx])

    # Fill any remaining slots with distinct badge profiles or size spread.
    if len(chosen) < max_count:
        seen_badges = {tuple(it[0].badges) for it in chosen}
        for it in sorted(verified, key=lambda x: (x[2], x[0].gz_bytes)):
            if len(chosen) >= max_count:
                break
            if tuple(it[0].badges) not in seen_badges:
                _add(it)
                seen_badges.add(tuple(it[0].badges))
        for it in by_gz:
            if len(chosen) >= max_count:
                break
            _add(it)

    return chosen


def write_variant(cand: Candidate, backends: list[str], impls_dir: Path) -> Path:
    dest = impls_dir / cand.lang / cand.task / "tuned" / cand.variant
    dest.mkdir(parents=True, exist_ok=True)
    src_name = _source_filename(cand)
    (dest / src_name).write_text(cand.code, encoding="utf-8")

    def _toml_list(xs: list[str]) -> str:
        return "[" + ", ".join(json.dumps(x) for x in xs) + "]"

    lines = [
        f'entry = {json.dumps(src_name)}',
        f'sources = [{json.dumps(src_name)}]',
        'tracks = ["tuned"]',
        f'variant = {json.dumps(cand.variant)}',
        f'badges = {_toml_list(cand.badges)}',
        f'backends = {_toml_list(backends)}',
        'profiles = ["opt"]',
    ]
    if cand.extra_flags:
        lines.append(f'extra_flags = {_toml_list(cand.extra_flags)}')
    lines.append(f'# origin: {cand.origin_ref}')
    (dest / "impl.toml").write_text("\n".join(lines) + "\n", encoding="utf-8")
    return dest


def _ensure_repo(url: str, sparse_path: str, tmp_root: Path, name: str) -> Path:
    dst = tmp_root / name
    subprocess.run(
        ["git", "clone", "--depth", "1", "--filter=blob:none", "--sparse", url, str(dst)],
        check=True,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    subprocess.run(
        ["git", "-C", str(dst), "sparse-checkout", "set", sparse_path],
        check=True,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    return dst


def main(argv: list[str] | None = None) -> int:
    ap = argparse.ArgumentParser(description="Import verified CLBG/PLB tuned benchmark variants.")
    ap.add_argument("--clbg-dir", type=Path, help="Local checkout of benchmarksgame (optional)")
    ap.add_argument("--plb-dir", type=Path, help="Local checkout of Programming-Language-Benchmarks (optional)")
    ap.add_argument("--langs", required=True, help="Comma-separated target language IDs (e.g. c,rust,zig,d,go,ocaml,node)")
    ap.add_argument("--tasks", help="Comma-separated task IDs (default: all supported CLBG + D3/D4 tasks)")
    ap.add_argument("--max-per-lang-task", type=int, default=4, help="Max verified variants kept per (lang, task) (default: 4)")
    ap.add_argument("--jobs", type=int, default=4, help="Parallel verification workers (default: 4)")
    ap.add_argument("--mem-max", default="2G", help="Per-candidate memory cap (default: 2G)")
    ap.add_argument("--timeout", type=int, default=30, help="Per-build/run timeout seconds (default: 30)")
    ap.add_argument("--clean-existing", action="store_true", help="Remove existing tuned/<variant> dirs for selected langs/tasks before writing")
    ap.add_argument("--dry-run", action="store_true", help="Verify and report without writing files")
    args = ap.parse_args(argv)

    langs_filter = {x.strip() for x in args.langs.split(",") if x.strip()}
    all_langs = schema.load_all_langs()
    all_tasks = schema.load_all_tasks()
    tasks_filter = (
        {x.strip() for x in args.tasks.split(",") if x.strip()}
        if args.tasks
        else {tid for tid, t in all_tasks.items() if t.kind == "runtime"}
    )

    with tempfile.TemporaryDirectory(prefix="disp-corpus-import-") as tmp_s:
        tmp_root = Path(tmp_s)
        clbg_dir = args.clbg_dir
        plb_dir = args.plb_dir
        if clbg_dir is None:
            print("[import] cloning Debian CLBG sparse checkout...", file=sys.stderr)
            clbg_dir = _ensure_repo(CLBG_URL, "public/program", tmp_root, "clbg")
        if plb_dir is None:
            print("[import] cloning PLB sparse checkout...", file=sys.stderr)
            plb_dir = _ensure_repo(PLB_URL, "bench/algorithm", tmp_root, "plb")

        raw_cands = collect_clbg_candidates(clbg_dir, langs_filter, tasks_filter) + collect_plb_candidates(
            plb_dir, langs_filter, tasks_filter
        )

        # Avoid duplicating existing non-tuned implementations (e.g. strict-algo).
        existing_hashes: set[tuple[str, str, str]] = set()
        for imp in schema.discover_impls(langs=sorted(langs_filter), tasks=sorted(tasks_filter)):
            if imp.track != "tuned" and imp.entry.is_file():
                sha = hashlib.sha256(imp.entry.read_bytes()).hexdigest()
                existing_hashes.add((imp.lang, imp.task, sha))

        cands = deduplicate_candidates(raw_cands, existing_hashes)
        print(
            f"[import] discovered {len(raw_cands)} raw candidates -> {len(cands)} unique candidates across {sorted(langs_filter)}",
            file=sys.stderr,
        )

        # Probe available backends once.
        available_backends: dict[tuple[str, str], dict[str, Any] | None] = {}
        for l_id in sorted(langs_filter):
            l_spec = all_langs.get(l_id)
            if not l_spec:
                continue
            for b_id, b_spec in l_spec.backends.items():
                available_backends[(l_id, b_id)] = schema.probe_backend(l_spec, b_spec)

        # Precompute oracle vectors + smoke stdin per active task.
        pub_by_task: dict[str, list[dict[str, Any]]] = {}
        hold_by_task: dict[str, list[dict[str, Any]]] = {}
        smoke_stdin_by_task: dict[str, bytes] = {}
        gen_stdin_cache: dict[tuple[str, str], bytes] = {}

        active_task_ids = sorted({c.task for c in cands if c.task in all_tasks})
        for tid in active_task_ids:
            ts = all_tasks[tid]
            pub_by_task[tid] = verify.invoke_oracle_vectors(ts.oracle_path, "public")
            hold_by_task[tid] = verify.invoke_oracle_vectors(ts.oracle_path, "holdout")[:3]
            smoke = ts.workloads.get("smoke")
            s_in = b""
            if smoke:
                if smoke.stdin_file:
                    s_in = (ts.root_dir / smoke.stdin_file).read_bytes()
                elif smoke.stdin_generator and smoke.stdin_arg:
                    gk = (smoke.stdin_generator, smoke.stdin_arg)
                    if gk not in gen_stdin_cache:
                        gen_stdin_cache[gk] = verify.invoke_oracle_run(all_tasks[smoke.stdin_generator].oracle_path, smoke.stdin_arg)
                    s_in = gen_stdin_cache[gk]
            smoke_stdin_by_task[tid] = s_in

        # Share a single global build cache (Go/Zig) across workers.
        prev_gcache = os.environ.get("BENCH_GLOBAL_CACHE_DIR")
        if not prev_gcache:
            gcache_d = tmp_root / "gcache"
            gcache_d.mkdir(parents=True, exist_ok=True)
            os.environ["BENCH_GLOBAL_CACHE_DIR"] = str(gcache_d)

        verified_by_lt: dict[tuple[str, str], list[tuple[Candidate, list[str], float]]] = defaultdict(list)
        failed_count = 0
        try:
            def _check(c: Candidate) -> tuple[Candidate, bool, list[str], float | None, str]:
                ls = all_langs.get(c.lang)
                ts = all_tasks.get(c.task)
                if ls is None or ts is None:
                    return c, False, [], None, "unknown lang/task"
                ok, bks, ms, err = verify_candidate(
                    c,
                    lang_spec=ls,
                    task_spec=ts,
                    available_backends=available_backends,
                    pub_vecs=pub_by_task.get(c.task, []),
                    hold_vecs=hold_by_task.get(c.task, []),
                    smoke_stdin=smoke_stdin_by_task.get(c.task, b""),
                    mem_max=args.mem_max,
                    timeout_s=args.timeout,
                )
                return c, ok, bks, ms, err

            with concurrent.futures.ThreadPoolExecutor(max_workers=max(1, args.jobs)) as pool:
                for idx, (c, ok, bks, ms, err) in enumerate(pool.map(_check, cands), start=1):
                    if ok:
                        verified_by_lt[(c.lang, c.task)].append((c, bks, ms if ms is not None else 1e6))
                    else:
                        failed_count += 1
                    if idx % 20 == 0 or idx == len(cands):
                        n_ok = sum(len(v) for v in verified_by_lt.values())
                        print(f"[import] progress {idx}/{len(cands)} (verified={n_ok}, skipped={failed_count})", file=sys.stderr)
        finally:
            if prev_gcache is None:
                os.environ.pop("BENCH_GLOBAL_CACHE_DIR", None)
            else:
                os.environ["BENCH_GLOBAL_CACHE_DIR"] = prev_gcache

        summary: dict[str, Any] = {"written": [], "by_lang": defaultdict(int), "by_task": defaultdict(int)}
        if args.clean_existing and not args.dry_run:
            for l_id in langs_filter:
                for t_id in tasks_filter:
                    td = schema.IMPLS_DIR / l_id / t_id / "tuned"
                    if td.is_dir():
                        shutil.rmtree(td)

        for (l_id, t_id), items in sorted(verified_by_lt.items()):
            selected = select_pareto_diverse(items, args.max_per_lang_task)
            for cand, bks, ms in selected:
                if not args.dry_run:
                    write_variant(cand, bks, schema.IMPLS_DIR)
                summary["written"].append(
                    {
                        "lang": l_id,
                        "task": t_id,
                        "variant": cand.variant,
                        "backends": bks,
                        "badges": cand.badges,
                        "gz_bytes": cand.gz_bytes,
                        "smoke_ms": round(ms, 2),
                        "origin": cand.origin_ref,
                    }
                )
                summary["by_lang"][l_id] += 1
                summary["by_task"][t_id] += 1

        summary["by_lang"] = dict(summary["by_lang"])
        summary["by_task"] = dict(summary["by_task"])
        summary["total_written"] = len(summary["written"])
        summary["total_verified"] = sum(len(v) for v in verified_by_lt.values())
        summary["total_skipped"] = failed_count
        print(json.dumps(summary, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
