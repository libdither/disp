#!/usr/bin/env python
"""Cold and incremental Go builder supporting single-file and multi-package builds."""

from __future__ import annotations

import argparse
import os
from pathlib import Path
import shlex
import shutil
import subprocess
import sys
import uuid


def _read_module_path(go_mod: Path) -> str:
    for line in go_mod.read_text(encoding="utf-8", errors="replace").splitlines():
        s = line.strip()
        if s.startswith("module "):
            parts = s.split()
            if len(parts) >= 2:
                return parts[1]
    return "."


def main() -> int:
    ap = argparse.ArgumentParser(description="Go benchmark builder")
    ap.add_argument("--build-dir", required=True)
    ap.add_argument("--src-dir", default="")
    ap.add_argument("--out", default="")
    ap.add_argument("--check", action="store_true")
    ap.add_argument("--incr", action="store_true")
    ap.add_argument("--compiler", choices=("gc", "gccgo", "tinygo"), default="gc")
    ap.add_argument("--gcflags", default="")
    ap.add_argument("--gccgoflags", default="")
    ap.add_argument("--tinygoflags", default="")
    ap.add_argument("--ldflags", default="")
    ap.add_argument("--extra", default="")
    ap.add_argument("sources", nargs="+")
    args = ap.parse_args()

    build_dir = Path(args.build_dir).resolve()
    build_dir.mkdir(parents=True, exist_ok=True)
    go_sources = [Path(s).resolve() for s in args.sources if Path(s).suffix == ".go"]
    if not go_sources:
        print("build_go.py: no .go sources provided", file=sys.stderr)
        return 2

    src_dir = Path(args.src_dir).resolve() if args.src_dir else go_sources[0].parent
    go_mod = src_dir / "go.mod"
    is_mod = go_mod.is_file()

    env = os.environ.copy()
    env["CGO_ENABLED"] = "0"
    env.setdefault("GOPATH", str(build_dir / "gopath"))
    env.setdefault("GOMODCACHE", str(build_dir / "gomodcache"))

    if args.check:
        if is_mod:
            cmd = ["go", "vet", "./..."]
            cwd = src_dir
        else:
            cmd = ["go", "vet", *(str(s) for s in go_sources)]
            cwd = src_dir
        return subprocess.run(cmd, cwd=cwd, env=env).returncode

    if not args.out:
        print("build_go.py: --out required when not using --check", file=sys.stderr)
        return 2

    out_path = Path(args.out).resolve()
    out_path.parent.mkdir(parents=True, exist_ok=True)

    # Scope cache invalidation strictly to local user packages so Go's stdlib
    # stays cached in GOCACHE (matching prebuilt stdlibs in C/Rust/OCaml/Lean).
    if is_mod:
        mod_path = _read_module_path(go_mod)
        pkg_pattern = f"{mod_path}/..."
        cwd = src_dir
        targets = ["."]
    else:
        pkg_pattern = "command-line-arguments"
        cwd = src_dir
        targets = [str(s) for s in go_sources]

    trim_salt = f"incr_{build_dir}" if args.incr else f"cold_{uuid.uuid4().hex}"
    if args.compiler == "tinygo":
        # TinyGo interprets a `.bin` suffix as a raw firmware image rather than a Linux ELF executable.
        raw_out = build_dir / f"{out_path.stem}_tinygo_exe"
        tg_parts = shlex.split(args.tinygoflags)
        cmd = ["tinygo", "build", *tg_parts]
        if args.ldflags.strip():
            cmd.append(f"-ldflags={args.ldflags.strip()}")
        if args.extra.strip():
            cmd.extend(shlex.split(args.extra))
        cmd.extend(["-o", str(raw_out), *targets])
        rc = subprocess.run(cmd, cwd=cwd, env=env).returncode
        if rc == 0:
            shutil.move(str(raw_out), str(out_path))
        return rc
    if args.compiler == "gccgo":
        gccgo_parts = shlex.split(args.gccgoflags)
        gccgo_parts.append(f"-fdebug-prefix-map=/bench_cold_salt=/{trim_salt}")
        gccgo_arg = f"{pkg_pattern}={' '.join(gccgo_parts)}"
        cmd = ["go", "build", "-compiler", "gccgo", f"-gccgoflags={gccgo_arg}"]
    else:
        gc_parts = shlex.split(args.gcflags)
        gc_parts.append(f"-trimpath={trim_salt}")
        gc_arg = f"{pkg_pattern}={' '.join(gc_parts)}"
        cmd = ["go", "build", f"-gcflags={gc_arg}"]
        if args.ldflags.strip():
            cmd.append(f"-ldflags={args.ldflags.strip()}")
    if args.extra.strip():
        cmd.extend(shlex.split(args.extra))
    cmd.extend(["-o", str(out_path), *targets])
    return subprocess.run(cmd, cwd=cwd, env=env).returncode


if __name__ == "__main__":
    raise SystemExit(main())
