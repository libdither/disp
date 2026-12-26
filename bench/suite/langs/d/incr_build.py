#!/usr/bin/env python
"""Per-object incremental D builder with local module import dependency tracking."""

from __future__ import annotations

import argparse
import hashlib
import json
from pathlib import Path
import re
import shlex
import subprocess
import sys

MODULE_RE = re.compile(r"^\s*module\s+([A-Za-z_][A-Za-z0-9_.]*)\s*;", re.MULTILINE)
IMPORT_RE = re.compile(r"^\s*(?:public\s+|static\s+)?import\s+([^;]+);", re.MULTILINE)


def file_digest(path: Path, cache: dict[Path, str]) -> str:
    resolved = path.resolve()
    if resolved not in cache:
        cache[resolved] = hashlib.blake2b(resolved.read_bytes(), digest_size=16).hexdigest()
    return cache[resolved]


def parse_local_imports(path: Path, local_modules: dict[str, Path]) -> list[Path]:
    try:
        text = path.read_text(encoding="utf-8", errors="replace")
    except OSError:
        return []
    deps: list[Path] = []
    for stmt in IMPORT_RE.findall(text):
        # Strip selective imports (e.g. `mod_0 : shared_mix`) and split comma lists.
        head = stmt.split(":", 1)[0]
        for item in head.split(","):
            mod = item.strip()
            if "=" in mod:
                mod = mod.split("=", 1)[1].strip()
            if mod in local_modules:
                deps.append(local_modules[mod])
    return deps


def transitive_deps(src: Path, local_modules: dict[str, Path]) -> list[Path]:
    seen: set[Path] = {src.resolve()}
    stack: list[Path] = [src.resolve()]
    deps: list[Path] = []
    while stack:
        cur = stack.pop()
        for dep in parse_local_imports(cur, local_modules):
            rdep = dep.resolve()
            if rdep not in seen:
                seen.add(rdep)
                deps.append(rdep)
                stack.append(rdep)
    deps.sort()
    return deps


def sig_hash(parts: list[str]) -> str:
    h = hashlib.blake2b(digest_size=16)
    for p in parts:
        h.update(p.encode("utf-8"))
        h.update(b"\0")
    return h.hexdigest()


def main() -> int:
    ap = argparse.ArgumentParser(description="Incremental per-module D builder")
    ap.add_argument("--dc", required=True)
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

    d_sources = [Path(s).resolve() for s in args.sources if Path(s).suffix == ".d"]
    if not d_sources:
        print("incr_build.py: no .d sources provided", file=sys.stderr)
        return 2

    src_dir = Path(args.src_dir).resolve() if args.src_dir else d_sources[0].parent

    local_modules: dict[str, Path] = {}
    for src in d_sources:
        local_modules[src.stem] = src
        try:
            m = MODULE_RE.search(src.read_text(encoding="utf-8", errors="replace"))
            if m:
                local_modules[m.group(1)] = src
        except OSError:
            pass

    compile_flags = shlex.split(args.flags)
    ldflags = shlex.split(args.ldflags)
    import_flag = f"-I={src_dir}"

    digest_cache: dict[Path, str] = {}
    state_dirty = False

    if args.check:
        for src in d_sources:
            src_key = str(src)
            deps = transitive_deps(src, local_modules)
            parts = [args.dc, "check", *compile_flags, src_key, file_digest(src, digest_cache)]
            for d in deps:
                parts.extend([str(d), file_digest(d, digest_cache)])
            csig = sig_hash(parts)
            if state["checks"].get(src_key) != csig:
                cmd = [args.dc, "-o-", import_flag, *compile_flags, str(src)]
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
    link_parts: list[str] = [args.dc, str(out_path), *ldflags]
    any_compiled = False

    for src in d_sources:
        src_key = str(src)
        deps = transitive_deps(src, local_modules)
        parts = [args.dc, "obj", *compile_flags, src_key, file_digest(src, digest_cache)]
        for d in deps:
            parts.extend([str(d), file_digest(d, digest_cache)])
        csig = sig_hash(parts)

        path_tag = hashlib.blake2b(src_key.encode("utf-8"), digest_size=6).hexdigest()
        obj_path = obj_dir / f"{src.stem}_{path_tag}.o"
        obj_paths.append(obj_path)
        link_parts.extend([str(obj_path), csig])

        if not obj_path.is_file() or state["objs"].get(src_key) != csig:
            cmd = [args.dc, "-c", import_flag, *compile_flags, f"-of={obj_path}", str(src)]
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
        cmd = [args.dc, *ldflags, f"-od={obj_dir}", f"-of={out_path}", *(str(p) for p in obj_paths)]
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
