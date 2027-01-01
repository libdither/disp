#!/usr/bin/env python
"""Compile ordered CakeML units as one program, then link the release FFI."""

import argparse
import os
import platform
from pathlib import Path
import subprocess
import sys


def main() -> int:
    parser = argparse.ArgumentParser()
    mode = parser.add_mutually_exclusive_group(required=True)
    mode.add_argument("--check", action="store_true")
    mode.add_argument("--out", type=Path)
    parser.add_argument("--build-dir", type=Path, required=True)
    parser.add_argument("sources", nargs="+", type=Path)
    args = parser.parse_args()
    target = {"x86_64": "x64", "aarch64": "arm8"}.get(platform.machine())
    if not target:
        parser.error(f"unsupported host {platform.machine()}")
    program = b"\n".join(src.read_bytes() for src in args.sources)
    env = dict(os.environ, CML_HEAP_SIZE="1024", CML_STACK_SIZE="128")
    cmd = ["cake", f"--target={target}"]
    if args.check:
        # --types writes the entire basis signature to stderr on success.
        result = subprocess.run(cmd + ["--types"], input=program, env=env, capture_output=True)
        if result.returncode:
            sys.stderr.buffer.write(result.stderr + result.stdout)
        return result.returncode

    ffi = os.environ.get("CAKEML_BASIS_FFI")
    if not ffi:
        parser.error("CAKEML_BASIS_FFI missing (use the cakeml shell)")
    args.build_dir.mkdir(parents=True, exist_ok=True)
    asm = args.build_dir / "program.S"
    with asm.open("wb") as output:
        result = subprocess.run(cmd, input=program, stdout=output, env=env)
    if result.returncode:
        return result.returncode
    return subprocess.call(["gcc", "-O2", asm, ffi, "-lm", "-o", args.out])


if __name__ == "__main__":
    sys.exit(main())
