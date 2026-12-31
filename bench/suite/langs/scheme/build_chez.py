#!/usr/bin/env python
"""Compile Chez Scheme libraries and program to native .so object files."""

from __future__ import annotations

import argparse
from pathlib import Path
import subprocess

OPT_LEVEL = {
    "check": 0,
    "dev": 0,
    "opt": 2,
    "max": 3,
}


def scm_str(s: str) -> str:
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'


def main() -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--profile", choices=tuple(OPT_LEVEL), required=True)
    ap.add_argument("--build-dir", type=Path, required=True)
    ap.add_argument("--out", type=Path)
    ap.add_argument("--incr", action="store_true")
    ap.add_argument("sources", nargs="+")
    args = ap.parse_args()

    bdir = args.build_dir.resolve()
    lib_dir = bdir / "lib"
    lib_dir.mkdir(parents=True, exist_ok=True)

    stamp = bdir / "profile.stamp"
    same_profile = stamp.is_file() and stamp.read_text(encoding="utf-8").strip() == args.profile
    if not args.incr or not same_profile:
        stamp.write_text(args.profile + "\n", encoding="utf-8")

    srcs = [Path(s).resolve() for s in args.sources]
    libs = [p for p in srcs if p.suffix == ".sls"]
    progs = [p for p in srcs if p.suffix != ".sls"]
    if not progs:
        progs = [srcs[-1]]
        libs = srcs[:-1]
    entry = progs[-1]

    out_path = args.out.resolve() if args.out is not None else (bdir / "check_out.so")
    out_path.parent.mkdir(parents=True, exist_ok=True)

    src_dirs = sorted({str(p.parent) for p in srcs})
    dir_pairs = " ".join(f"(cons {scm_str(d)} {scm_str(str(lib_dir))})" for d in src_dirs)
    dir_pairs += f" (cons {scm_str(str(lib_dir))} {scm_str(str(lib_dir))})"

    opt = OPT_LEVEL[args.profile]
    lines = [
        "(import (chezscheme))",
        f"(optimize-level {opt})",
        f"(generate-inspector-information {'#t' if args.profile == 'dev' else '#f'})",
        "(compile-imported-libraries #f)",
        f"(library-directories (list {dir_pairs}))",
    ]

    any_changed = not (args.incr and same_profile)
    need_run = False
    for lib in libs:
        dst = lib_dir / f"{lib.stem}.so"
        up_to_date = (
            not any_changed
            and dst.is_file()
            and dst.stat().st_mtime_ns >= lib.stat().st_mtime_ns
        )
        if not up_to_date:
            any_changed = True
            need_run = True
            lines.append(f"(compile-library {scm_str(str(lib))} {scm_str(str(dst))})")

    prog_up_to_date = (
        not any_changed
        and out_path.is_file()
        and out_path.stat().st_mtime_ns >= entry.stat().st_mtime_ns
    )
    if not prog_up_to_date:
        need_run = True
        lines.append(f"(compile-program {scm_str(str(entry))} {scm_str(str(out_path))})")

    if need_run:
        driver = bdir / "build_driver.ss"
        driver.write_text("\n".join(lines) + "\n", encoding="utf-8")
        proc = subprocess.run(["scheme", "--script", str(driver)])
        if proc.returncode != 0:
            return proc.returncode
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
