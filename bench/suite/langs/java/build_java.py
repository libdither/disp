#!/usr/bin/env python
"""Out-of-tree cold and incremental Java builder (javac + runnable JAR)."""

from __future__ import annotations

import argparse
import hashlib
import json
from pathlib import Path
import shlex
import shutil
import subprocess
import sys
import zipfile


def file_digest(path: Path) -> str:
    return hashlib.blake2b(path.read_bytes(), digest_size=16).hexdigest()


def sig_hash(parts: list[str]) -> str:
    h = hashlib.blake2b(digest_size=16)
    for p in parts:
        h.update(p.encode("utf-8"))
        h.update(b"\0")
    return h.hexdigest()


def detect_main_class(classes_dir: Path, java_sources: list[Path], default: str = "Main") -> str:
    if (classes_dir / f"{default}.class").is_file():
        return default
    for s in java_sources:
        if (classes_dir / f"{s.stem}.class").is_file():
            return s.stem
    top = sorted(p.stem for p in classes_dir.glob("*.class") if "$" not in p.stem)
    return top[0] if top else default


def write_runnable_jar(classes_dir: Path, out_path: Path, main_class: str = "Main", java_sources: list[Path] | None = None) -> None:
    resolved_main = detect_main_class(classes_dir, java_sources or [], main_class)
    out_path.parent.mkdir(parents=True, exist_ok=True)
    tmp_out = out_path.with_name(out_path.name + ".tmp")
    manifest = f"Manifest-Version: 1.0\nMain-Class: {resolved_main}\n\n"
    class_files = sorted(classes_dir.rglob("*.class"))
    with zipfile.ZipFile(tmp_out, "w", compression=zipfile.ZIP_STORED) as zf:
        zf.writestr("META-INF/MANIFEST.MF", manifest)
        for cf in class_files:
            zf.write(cf, cf.relative_to(classes_dir).as_posix())
    tmp_out.replace(out_path)


def main() -> int:
    ap = argparse.ArgumentParser(description="Out-of-tree Java builder")
    ap.add_argument("--build-dir", required=True)
    ap.add_argument("--out", default="")
    ap.add_argument("--check", action="store_true")
    ap.add_argument("--incr", action="store_true")
    ap.add_argument("--flags", default="")
    ap.add_argument("--javac", default="javac")
    ap.add_argument("--main-class", default="Main")
    ap.add_argument("sources", nargs="+")
    args = ap.parse_args()

    java_sources = [Path(s).resolve() for s in args.sources if Path(s).suffix == ".java"]
    if not java_sources:
        print("build_java.py: no .java sources provided", file=sys.stderr)
        return 2

    if not args.check and not args.out:
        print("build_java.py: --out required when not using --check", file=sys.stderr)
        return 2

    build_dir = Path(args.build_dir).resolve()
    classes_dir = build_dir / ("check_classes" if args.check else "classes")
    state_path = build_dir / ("incr_check_state.json" if args.check else "incr_state.json")
    flags = shlex.split(args.flags)

    if not args.incr:
        if classes_dir.exists():
            shutil.rmtree(classes_dir, ignore_errors=True)
        classes_dir.mkdir(parents=True, exist_ok=True)
        cmd = [args.javac, "-proc:none", *flags, "-d", str(classes_dir), *(str(s) for s in java_sources)]
        res = subprocess.run(cmd)
        if res.returncode != 0:
            return res.returncode
        if not args.check:
            write_runnable_jar(classes_dir, Path(args.out).resolve(), args.main_class, java_sources)
        return 0

    state: dict = {"flags": "", "files": {}, "jar_sig": ""}
    if state_path.is_file():
        try:
            loaded = json.loads(state_path.read_text(encoding="utf-8"))
            if isinstance(loaded, dict):
                state.update(loaded)
        except (OSError, json.JSONDecodeError):
            pass

    flags_key = f"{args.javac} {' '.join(flags)}"
    cur_hashes: dict[str, str] = {str(s): file_digest(s) for s in java_sources}
    prev_files: dict[str, str] = state.get("files") if isinstance(state.get("files"), dict) else {}

    need_full = (not classes_dir.is_dir()) or (state.get("flags") != flags_key) or (not prev_files)
    if need_full:
        if classes_dir.exists():
            shutil.rmtree(classes_dir, ignore_errors=True)
        classes_dir.mkdir(parents=True, exist_ok=True)
        changed = list(java_sources)
        prev_files = {}
    else:
        changed = [s for s in java_sources if prev_files.get(str(s)) != cur_hashes[str(s)]]

    state_dirty = False
    if changed:
        # Remove stale .class files for modified top-level units so removed inner classes do not linger.
        for s in changed:
            stem = s.stem
            for old_cf in classes_dir.glob(f"{stem}.class"):
                old_cf.unlink(missing_ok=True)
            for old_cf in classes_dir.glob(f"{stem}$*.class"):
                old_cf.unlink(missing_ok=True)

        cmd = [args.javac, "-proc:none", *flags, "-cp", str(classes_dir), "-d", str(classes_dir), *(str(s) for s in changed)]
        res = subprocess.run(cmd)
        if res.returncode != 0:
            for s in changed:
                prev_files.pop(str(s), None)
            state["flags"] = flags_key
            state["files"] = prev_files
            state["jar_sig"] = ""
            build_dir.mkdir(parents=True, exist_ok=True)
            state_path.write_text(json.dumps(state), encoding="utf-8")
            return res.returncode

        for s in changed:
            prev_files[str(s)] = cur_hashes[str(s)]
        state["flags"] = flags_key
        state["files"] = prev_files
        state_dirty = True

    if not args.check:
        out_path = Path(args.out).resolve()
        jar_parts = [flags_key, str(out_path), args.main_class]
        for s in java_sources:
            jar_parts.extend([str(s), cur_hashes[str(s)]])
        jsig = sig_hash(jar_parts)
        if changed or not out_path.is_file() or state.get("jar_sig") != jsig:
            write_runnable_jar(classes_dir, out_path, args.main_class, java_sources)
            state["jar_sig"] = jsig
            state_dirty = True

    if state_dirty:
        build_dir.mkdir(parents=True, exist_ok=True)
        state_path.write_text(json.dumps(state), encoding="utf-8")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
