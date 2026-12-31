#!/usr/bin/env python
"""Out-of-tree cold and incremental OCaml builder (`ocamlopt` / `ocamlc`)."""

from __future__ import annotations

import argparse
import hashlib
import json
from pathlib import Path
import shlex
import subprocess
import sys


def file_digest(path: Path) -> str:
    return hashlib.blake2b(path.read_bytes(), digest_size=16).hexdigest()


def sig_hash(parts: list[str]) -> str:
    h = hashlib.blake2b(digest_size=16)
    for p in parts:
        h.update(p.encode("utf-8"))
        h.update(b"\0")
    return h.hexdigest()


def main() -> int:
    ap = argparse.ArgumentParser(description="Out-of-tree OCaml builder")
    ap.add_argument("--compiler", choices=("ocamlopt", "ocamlc", "oxcamlopt"), required=True)
    ap.add_argument("--build-dir", required=True)
    ap.add_argument("--out", default="")
    ap.add_argument("--check", action="store_true")
    ap.add_argument("--incr", action="store_true")
    ap.add_argument("--flags", default="")
    ap.add_argument("sources", nargs="+")
    args = ap.parse_args()

    build_dir = Path(args.build_dir).resolve()
    obj_dir = build_dir / f"obj_{args.compiler}"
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

    ml_sources = [Path(s).resolve() for s in args.sources if Path(s).suffix in (".ml", ".mli")]
    if not ml_sources:
        print("build_ocaml.py: no .ml sources provided", file=sys.stderr)
        return 2

    flags = shlex.split(args.flags)
    is_native = args.compiler in ("ocamlopt", "oxcamlopt")
    ext = ".cmx" if is_native else ".cmo"
    state_dirty = False

    if args.check:
        upstream: list[str] = []
        for src in ml_sources:
            src_key = str(src)
            src_dig = file_digest(src)
            cmi_path = obj_dir / f"{src.stem}.cmi"
            # Track digests of prior compiled modules' .cmi files (topological order).
            parts = [args.compiler, "check", *flags, src_key, src_dig, *upstream]
            csig = sig_hash(parts)
            if not args.incr or not cmi_path.is_file() or state["checks"].get(src_key) != csig:
                cmd = [
                    args.compiler,
                    "-I",
                    str(obj_dir),
                    "-stop-after",
                    "typing",
                    *flags,
                    "-c",
                    "-o",
                    str(obj_dir / f"{src.stem}{ext}"),
                    str(src),
                ]
                res = subprocess.run(cmd)
                if res.returncode != 0:
                    state["checks"].pop(src_key, None)
                    if args.incr:
                        state_path.write_text(json.dumps(state), encoding="utf-8")
                    return res.returncode
                state["checks"][src_key] = csig
                state_dirty = True
            if cmi_path.is_file():
                upstream.append(f"{cmi_path.name}:{file_digest(cmi_path)}")
        if args.incr and state_dirty:
            state_path.write_text(json.dumps(state), encoding="utf-8")
        return 0

    if not args.out:
        print("build_ocaml.py: --out required when not using --check", file=sys.stderr)
        return 2

    out_path = Path(args.out).resolve()
    unit_paths: list[Path] = []
    upstream_digests: list[str] = []
    link_parts: list[str] = [args.compiler, str(out_path), *flags]
    any_compiled = False

    for src in ml_sources:
        src_key = str(src)
        src_dig = file_digest(src)
        if src.suffix == ".mli":
            out_unit = obj_dir / f"{src.stem}.cmi"
            parts = [args.compiler, "mli", *flags, src_key, src_dig, *upstream_digests]
            msig = sig_hash(parts)
            if not args.incr or not out_unit.is_file() or state["mods"].get(src_key) != msig:
                cmd = [args.compiler, "-I", str(obj_dir), *flags, "-c", "-o", str(out_unit), str(src)]
                res = subprocess.run(cmd)
                if res.returncode != 0:
                    state["mods"].pop(src_key, None)
                    if args.incr:
                        state_path.write_text(json.dumps(state), encoding="utf-8")
                    return res.returncode
                state["mods"][src_key] = msig
                any_compiled = True
                state_dirty = True
            upstream_digests.append(f"{out_unit.name}:{file_digest(out_unit)}")
            continue

        unit_path = obj_dir / f"{src.stem}{ext}"
        cmi_path = obj_dir / f"{src.stem}.cmi"
        unit_paths.append(unit_path)
        parts = [args.compiler, "ml", *flags, src_key, src_dig, *upstream_digests]
        msig = sig_hash(parts)
        link_parts.extend([str(unit_path), msig])

        if not args.incr or not unit_path.is_file() or state["mods"].get(src_key) != msig:
            cmd = [args.compiler, "-I", str(obj_dir), *flags, "-c", "-o", str(unit_path), str(src)]
            res = subprocess.run(cmd)
            if res.returncode != 0:
                state["mods"].pop(src_key, None)
                if args.incr:
                    state_path.write_text(json.dumps(state), encoding="utf-8")
                return res.returncode
            state["mods"][src_key] = msig
            any_compiled = True
            state_dirty = True

        if cmi_path.is_file():
            upstream_digests.append(f"{cmi_path.name}:{file_digest(cmi_path)}")
        if is_native and unit_path.is_file():
            upstream_digests.append(f"{unit_path.name}:{file_digest(unit_path)}")

    lsig = sig_hash(link_parts)
    if not args.incr or any_compiled or not out_path.is_file() or state.get("link") != lsig:
        out_path.parent.mkdir(parents=True, exist_ok=True)
        cmd = [args.compiler, "-I", str(obj_dir), *flags, *(str(u) for u in unit_paths), "-o", str(out_path)]
        res = subprocess.run(cmd)
        if res.returncode != 0:
            state["link"] = ""
            if args.incr:
                state_path.write_text(json.dumps(state), encoding="utf-8")
            return res.returncode
        state["link"] = lsig
        state_dirty = True

    if args.incr and state_dirty:
        state_path.write_text(json.dumps(state), encoding="utf-8")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
