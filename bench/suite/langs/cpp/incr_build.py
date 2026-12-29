#!/usr/bin/env python
"""Per-object incremental C++ builder with local header dependency tracking."""

from __future__ import annotations

import argparse
import hashlib
import json
from pathlib import Path
import re
import shlex
import subprocess
import sys

INCLUDE_RE = re.compile(r'^\s*#\s*include\s*"([^"]+)"', re.MULTILINE)
CPP_EXTS = {".cpp", ".cc", ".cxx"}


def file_digest(path: Path, cache: dict[Path, str]) -> str:
    resolved = path.resolve()
    if resolved not in cache:
        cache[resolved] = hashlib.blake2b(resolved.read_bytes(), digest_size=16).hexdigest()
    return cache[resolved]


def resolve_local_headers(src: Path, search_dirs: list[Path]) -> list[Path]:
    seen: set[Path] = set()
    stack: list[Path] = [src.resolve()]
    headers: list[Path] = []
    while stack:
        cur = stack.pop()
        try:
            text = cur.read_text(encoding="utf-8", errors="replace")
        except OSError:
            continue
        for inc in INCLUDE_RE.findall(text):
            candidates = [cur.parent / inc] + [d / inc for d in search_dirs]
            for cand in candidates:
                if cand.is_file():
                    rc = cand.resolve()
                    if rc not in seen:
                        seen.add(rc)
                        headers.append(rc)
                        stack.append(rc)
                    break
    headers.sort()
    return headers


def sig_hash(parts: list[str]) -> str:
    h = hashlib.blake2b(digest_size=16)
    for p in parts:
        h.update(p.encode("utf-8"))
        h.update(b"\0")
    return h.hexdigest()


def main() -> int:
    ap = argparse.ArgumentParser(description="Incremental per-module C++ builder")
    ap.add_argument("--cc", required=True)
    ap.add_argument("--build-dir", required=True)
    ap.add_argument("--src-dir", default="")
    ap.add_argument("--out", default="")
    ap.add_argument("--check", action="store_true")
    ap.add_argument("--flags", default="")
    ap.add_argument("--ldflags", default="")
    ap.add_argument("sources", nargs="+")
    args = ap.parse_args()

    build_dir = Path(args.build_dir).resolve()
    obj_dir = build_dir / "obj"
    obj_dir.mkdir(parents=True, exist_ok=True)
    state_path = build_dir / "incr_state.json"

    state: dict = {"objs": {}, "checks": {}, "link": ""}
    if state_path.is_file():
        try:
            loaded = json.loads(state_path.read_text(encoding="utf-8"))
            if isinstance(loaded, dict):
                state.update(loaded)
        except (OSError, json.JSONDecodeError):
            pass

    cpp_sources = [Path(s).resolve() for s in args.sources if Path(s).suffix in CPP_EXTS]
    if not cpp_sources:
        print("incr_build.py: no C++ sources provided", file=sys.stderr)
        return 2

    search_dirs: list[Path] = []
    if args.src_dir:
        search_dirs.append(Path(args.src_dir).resolve())
    for s in cpp_sources:
        if s.parent not in search_dirs:
            search_dirs.append(s.parent)

    compile_flags = shlex.split(args.flags)
    if args.src_dir:
        compile_flags = [f"-I{Path(args.src_dir).resolve()}"] + compile_flags
    raw_ldflags = shlex.split(args.ldflags)
    link_opts = [f for f in raw_ldflags if not f.startswith("-l")]
    link_libs = [f for f in raw_ldflags if f.startswith("-l")]

    digest_cache: dict[Path, str] = {}
    state_dirty = False

    if args.check:
        for src in cpp_sources:
            src_key = str(src)
            hdrs = resolve_local_headers(src, search_dirs)
            parts = [args.cc, "check", *compile_flags, src_key, file_digest(src, digest_cache)]
            for h in hdrs:
                parts.extend([str(h), file_digest(h, digest_cache)])
            csig = sig_hash(parts)
            if state["checks"].get(src_key) != csig:
                cmd = [args.cc, "-fsyntax-only", *compile_flags, str(src)]
                res = subprocess.run(cmd)
                if res.returncode != 0:
                    state["checks"].pop(src_key, None)
                    state_path.write_text(json.dumps(state), encoding="utf-8")
                    return res.returncode
                state["checks"][src_key] = csig
                state_dirty = True
        if state_dirty:
            state_path.write_text(json.dumps(state), encoding="utf-8")
        return 0

    if not args.out:
        print("incr_build.py: --out required when not using --check", file=sys.stderr)
        return 2

    out_path = Path(args.out).resolve()
    obj_paths: list[Path] = []
    link_parts: list[str] = [args.cc, str(out_path), *raw_ldflags]
    any_compiled = False

    for src in cpp_sources:
        src_key = str(src)
        hdrs = resolve_local_headers(src, search_dirs)
        parts = [args.cc, "obj", *compile_flags, src_key, file_digest(src, digest_cache)]
        for h in hdrs:
            parts.extend([str(h), file_digest(h, digest_cache)])
        csig = sig_hash(parts)

        path_tag = hashlib.blake2b(src_key.encode("utf-8"), digest_size=6).hexdigest()
        obj_path = obj_dir / f"{src.stem}_{path_tag}.o"
        obj_paths.append(obj_path)
        link_parts.extend([str(obj_path), csig])

        if not obj_path.is_file() or state["objs"].get(src_key) != csig:
            cmd = [args.cc, "-c", *compile_flags, str(src), "-o", str(obj_path)]
            res = subprocess.run(cmd)
            if res.returncode != 0:
                state["objs"].pop(src_key, None)
                state_path.write_text(json.dumps(state), encoding="utf-8")
                return res.returncode
            state["objs"][src_key] = csig
            any_compiled = True
            state_dirty = True

    lsig = sig_hash(link_parts)
    if any_compiled or not out_path.is_file() or state.get("link") != lsig:
        out_path.parent.mkdir(parents=True, exist_ok=True)
        cmd = [args.cc, *link_opts, *(str(p) for p in obj_paths), "-o", str(out_path), *link_libs]
        res = subprocess.run(cmd)
        if res.returncode != 0:
            state["link"] = ""
            state_path.write_text(json.dumps(state), encoding="utf-8")
            return res.returncode
        state["link"] = lsig
        state_dirty = True

    if state_dirty:
        state_path.write_text(json.dumps(state), encoding="utf-8")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
