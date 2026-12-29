#!/usr/bin/env python
"""Out-of-tree cold and incremental Haskell builder (`ghc --make`)."""

from __future__ import annotations

import argparse
import hashlib
from pathlib import Path
import shlex
import shutil
import subprocess
import sys


def main() -> int:
    ap = argparse.ArgumentParser(description="Out-of-tree Haskell builder")
    ap.add_argument("--build-dir", required=True)
    ap.add_argument("--src-dir", default="")
    ap.add_argument("--out", default="")
    ap.add_argument("--check", action="store_true")
    ap.add_argument("--incr", action="store_true")
    ap.add_argument("--flags", default="")
    ap.add_argument("sources", nargs="+")
    args = ap.parse_args()

    hs_sources = [Path(s).resolve() for s in args.sources if Path(s).suffix == ".hs"]
    if not hs_sources:
        print("build_haskell.py: no .hs sources provided", file=sys.stderr)
        return 2

    build_dir = Path(args.build_dir).resolve()
    mode_key = f"{'check' if args.check else 'build'}:{args.flags}"
    tag = hashlib.blake2b(mode_key.encode("utf-8"), digest_size=6).hexdigest()
    obj_dir = build_dir / f"obj_ghc_{tag}"

    if not args.incr and obj_dir.exists():
        shutil.rmtree(obj_dir, ignore_errors=True)
    obj_dir.mkdir(parents=True, exist_ok=True)

    search_dirs: list[Path] = []
    if args.src_dir:
        search_dirs.append(Path(args.src_dir).resolve())
    for s in hs_sources:
        if s.parent not in search_dirs:
            search_dirs.append(s.parent)

    flags = shlex.split(args.flags)
    cmd = ["ghc", "--make", "-outputdir", str(obj_dir), "-i"]
    for d in search_dirs:
        cmd.append(f"-i{d}")

    if not args.incr:
        cmd.append("-fforce-recomp")

    if args.check:
        cmd.extend(["-fno-code", "-fwrite-interface", *flags, *(str(s) for s in hs_sources)])
        res = subprocess.run(cmd)
        return res.returncode

    if not args.out:
        print("build_haskell.py: --out required when not using --check", file=sys.stderr)
        return 2

    out_path = Path(args.out).resolve()
    out_path.parent.mkdir(parents=True, exist_ok=True)
    cmd.extend([*flags, *(str(s) for s in hs_sources), "-o", str(out_path)])
    res = subprocess.run(cmd)
    return res.returncode


if __name__ == "__main__":
    raise SystemExit(main())
