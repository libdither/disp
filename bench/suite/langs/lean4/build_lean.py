#!/usr/bin/env python
"""Out-of-tree cold and incremental Lean 4 builder (`lean` + `leanc`)."""

from __future__ import annotations

import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import shlex
import subprocess
import sys

IMPORT_RE = re.compile(r"^\s*import\s+([A-Za-z_][A-Za-z0-9_.]*)", re.MULTILINE)


def file_digest(path: Path) -> str:
    return hashlib.blake2b(path.read_bytes(), digest_size=16).hexdigest()


def sig_hash(parts: list[str]) -> str:
    h = hashlib.blake2b(digest_size=16)
    for p in parts:
        h.update(p.encode("utf-8"))
        h.update(b"\0")
    return h.hexdigest()


def module_rel_path(src: Path, src_dir: Path) -> Path:
    try:
        return src.relative_to(src_dir)
    except ValueError:
        return Path(src.name)


def main() -> int:
    ap = argparse.ArgumentParser(description="Out-of-tree Lean 4 builder")
    ap.add_argument("--build-dir", required=True)
    ap.add_argument("--src-dir", default="")
    ap.add_argument("--out", default="")
    ap.add_argument("--check", action="store_true")
    ap.add_argument("--incr", action="store_true")
    ap.add_argument("--verified", action="store_true")
    ap.add_argument("--copt", default="-O2")
    ap.add_argument("sources", nargs="+")
    args = ap.parse_args()

    build_dir = Path(args.build_dir).resolve()
    obj_dir = build_dir / "lean_obj"
    obj_dir.mkdir(parents=True, exist_ok=True)
    state_path = obj_dir / "incr_state.json"

    state: dict = {"mods": {}, "checks": {}, "link": ""}
    if args.incr and state_path.is_file():
        try:
            loaded = json.loads(state_path.read_text(encoding="utf-8"))
            if isinstance(loaded, dict):
                state.update(loaded)
        except (OSError, json.JSONDecodeError):
            pass

    lean_sources = [Path(s).resolve() for s in args.sources if Path(s).suffix == ".lean"]
    if not lean_sources:
        print("build_lean.py: no .lean sources provided", file=sys.stderr)
        return 2

    src_dir = Path(args.src_dir).resolve() if args.src_dir else lean_sources[0].parent
    copt_flags = shlex.split(args.copt)
    if not any(f.startswith("-ffp-contract=") for f in copt_flags):
        copt_flags = [*copt_flags, "-ffp-contract=off"]
    lean_extra = ["-DwarningAsError=true"] if args.verified else []

    env = os.environ.copy()
    existing_lp = env.get("LEAN_PATH", "")
    env["LEAN_PATH"] = f"{obj_dir}:{existing_lp}" if existing_lp else str(obj_dir)

    # Map local module names (e.g. "Mod0" or "Pkg.Mod0") to their .olean paths.
    mod_to_olean: dict[str, Path] = {}
    for s in lean_sources:
        rel = module_rel_path(s, src_dir).with_suffix("")
        mod_name = ".".join(rel.parts)
        mod_to_olean[mod_name] = obj_dir / rel.with_suffix(".olean")

    state_dirty = False
    obj_paths: list[Path] = []
    link_parts: list[str] = ["leanc", str(args.out), *copt_flags]
    any_compiled = False

    for src in lean_sources:
        src_key = str(src)
        rel = module_rel_path(src, src_dir)
        mod_stem = rel.with_suffix("")
        mod_name = ".".join(mod_stem.parts)
        olean_path = obj_dir / mod_stem.with_suffix(".olean")
        c_path = obj_dir / mod_stem.with_suffix(".c")
        o_path = obj_dir / mod_stem.with_suffix(".o")
        olean_path.parent.mkdir(parents=True, exist_ok=True)

        src_text = src.read_text(encoding="utf-8", errors="replace")
        src_dig = hashlib.blake2b(src_text.encode("utf-8"), digest_size=16).hexdigest()
        dep_digests: list[str] = []
        for imp in IMPORT_RE.findall(src_text):
            dep_ol = mod_to_olean.get(imp)
            if dep_ol is not None and dep_ol.is_file():
                dep_digests.append(f"{imp}:{file_digest(dep_ol)}")

        if args.check:
            parts = ["lean", "check", *lean_extra, mod_name, src_dig, *dep_digests]
            csig = sig_hash(parts)
            if not args.incr or not olean_path.is_file() or state["checks"].get(src_key) != csig:
                cmd = ["lean", f"--root={src_dir}", *lean_extra, "-o", str(olean_path), str(src)]
                res = subprocess.run(cmd, env=env)
                if res.returncode != 0:
                    state["checks"].pop(src_key, None)
                    if args.incr:
                        state_path.write_text(json.dumps(state), encoding="utf-8")
                    return res.returncode
                state["checks"][src_key] = csig
                state_dirty = True
            continue

        obj_paths.append(o_path)
        parts = ["lean", "compile", *lean_extra, *copt_flags, mod_name, src_dig, *dep_digests]
        msig = sig_hash(parts)
        link_parts.extend([str(o_path), msig])

        if not args.incr or not o_path.is_file() or not olean_path.is_file() or state["mods"].get(src_key) != msig:
            cmd = [
                "lean",
                f"--root={src_dir}",
                *lean_extra,
                "-o",
                str(olean_path),
                "-c",
                str(c_path),
                str(src),
            ]
            res = subprocess.run(cmd, env=env)
            if res.returncode != 0:
                state["mods"].pop(src_key, None)
                if args.incr:
                    state_path.write_text(json.dumps(state), encoding="utf-8")
                return res.returncode

            ccmd = ["leanc", "-c", *copt_flags, "-o", str(o_path), str(c_path)]
            cres = subprocess.run(ccmd, env=env)
            if cres.returncode != 0:
                state["mods"].pop(src_key, None)
                if args.incr:
                    state_path.write_text(json.dumps(state), encoding="utf-8")
                return cres.returncode

            state["mods"][src_key] = msig
            any_compiled = True
            state_dirty = True

    if args.check:
        if args.incr and state_dirty:
            state_path.write_text(json.dumps(state), encoding="utf-8")
        return 0

    if not args.out:
        print("build_lean.py: --out required when not using --check", file=sys.stderr)
        return 2

    out_path = Path(args.out).resolve()
    lsig = sig_hash(link_parts)
    if not args.incr or any_compiled or not out_path.is_file() or state.get("link") != lsig:
        out_path.parent.mkdir(parents=True, exist_ok=True)
        lcmd = ["leanc", *copt_flags, "-o", str(out_path), *(str(o) for o in obj_paths)]
        lres = subprocess.run(lcmd, env=env)
        if lres.returncode != 0:
            state["link"] = ""
            if args.incr:
                state_path.write_text(json.dumps(state), encoding="utf-8")
            return lres.returncode
        state["link"] = lsig
        state_dirty = True

    if args.incr and state_dirty:
        state_path.write_text(json.dumps(state), encoding="utf-8")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
