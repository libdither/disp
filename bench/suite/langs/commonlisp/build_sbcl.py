#!/usr/bin/env python
"""Compile Common Lisp sources with SBCL into a combined FASL artifact."""

from __future__ import annotations

import argparse
from pathlib import Path
import subprocess
import sys

POLICY = {
    "check": "(optimize (speed 1) (safety 3) (debug 1))",
    "dev": "(optimize (speed 1) (safety 3) (debug 2))",
    "opt": "(optimize (speed 3) (safety 1) (debug 0))",
    "max": "(optimize (speed 3) (safety 0) (debug 0))",
}


def cl_str(s: str) -> str:
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'


def main() -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--profile", choices=tuple(POLICY), required=True)
    ap.add_argument("--build-dir", type=Path, required=True)
    ap.add_argument("--out", type=Path)
    ap.add_argument("--incr", action="store_true")
    ap.add_argument("sources", nargs="+")
    args = ap.parse_args()

    bdir = args.build_dir.resolve()
    fasl_dir = bdir / "fasls"
    fasl_dir.mkdir(parents=True, exist_ok=True)

    stamp = bdir / "profile.stamp"
    same_profile = stamp.is_file() and stamp.read_text(encoding="utf-8").strip() == args.profile
    if not args.incr or not same_profile:
        stamp.write_text(args.profile + "\n", encoding="utf-8")

    srcs = [Path(s).resolve() for s in args.sources]
    fasls: list[Path] = []
    compile_steps: list[str] = [
        f"(proclaim (quote {POLICY[args.profile]}))",
        "(setf *compile-verbose* nil *compile-print* nil *load-verbose* nil *load-print* nil)",
        "(handler-bind ((sb-ext:compiler-note #'muffle-warning))",
        "  (progn",
    ]
    need_compile = False
    for idx, src in enumerate(srcs):
        fasl = fasl_dir / f"{idx:04d}_{src.stem}.fasl"
        fasls.append(fasl)
        up_to_date = (
            args.incr
            and same_profile
            and fasl.is_file()
            and fasl.stat().st_mtime_ns >= src.stat().st_mtime_ns
        )
        if not up_to_date:
            need_compile = True
            compile_steps.append(
                f"    (multiple-value-bind (out warn fail) "
                f"(compile-file {cl_str(str(src))} :output-file {cl_str(str(fasl))}) "
                f"(declare (ignore out warn)) "
                f"(when fail (sb-ext:exit :code 1)))"
            )
        if idx + 1 < len(srcs):
            compile_steps.append(f"    (load {cl_str(str(fasl))})")
    compile_steps.append("  ))")

    if need_compile:
        script = bdir / "build_driver.lisp"
        script.write_text("\n".join(compile_steps) + "\n", encoding="utf-8")
        proc = subprocess.run(
            [
                "sbcl",
                "--noinform",
                "--no-userinit",
                "--no-sysinit",
                "--non-interactive",
                "--disable-debugger",
                "--load",
                str(script),
            ]
        )
        if proc.returncode != 0:
            return proc.returncode

    if args.out is not None and args.profile != "check":
        out = args.out.resolve()
        out.parent.mkdir(parents=True, exist_ok=True)
        with out.open("wb") as fh:
            for f in fasls:
                fh.write(f.read_bytes())
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
