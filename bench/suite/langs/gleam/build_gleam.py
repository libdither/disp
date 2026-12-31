#!/usr/bin/env python
"""Compile Gleam sources offline via gleam compile-package into an OTP .ez archive."""

from __future__ import annotations

import argparse
import os
from pathlib import Path
import shutil
import subprocess
import zipfile


def sync_sources(src_dir: Path, sources: list[Path]) -> None:
    src_dir.mkdir(parents=True, exist_ok=True)
    wanted: set[str] = set()
    for s in sources:
        name = s.name
        wanted.add(name)
        dst = src_dir / name
        data = s.read_bytes()
        if not dst.is_file() or dst.read_bytes() != data:
            dst.write_bytes(data)
    for existing in list(src_dir.iterdir()):
        if existing.is_file() and existing.name not in wanted:
            existing.unlink()


def main() -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--profile", choices=("check", "dev", "opt"), required=True)
    ap.add_argument("--build-dir", type=Path, required=True)
    ap.add_argument("--out", type=Path)
    ap.add_argument("--incr", action="store_true")
    ap.add_argument("sources", nargs="+")
    args = ap.parse_args()

    bdir = args.build_dir.resolve()
    bdir.mkdir(parents=True, exist_ok=True)
    pkg_dir = bdir / "pkg"
    gout_dir = bdir / "gleam_out"
    glib_dir = bdir / "gleam_lib"
    pkg_src = pkg_dir / "src"

    stamp = bdir / "profile.stamp"
    same_profile = stamp.is_file() and stamp.read_text(encoding="utf-8").strip() == args.profile
    if not args.incr or not same_profile:
        if gout_dir.exists():
            shutil.rmtree(gout_dir)
        stamp.write_text(args.profile + "\n", encoding="utf-8")

    pkg_dir.mkdir(parents=True, exist_ok=True)
    gout_dir.mkdir(parents=True, exist_ok=True)
    glib_dir.mkdir(parents=True, exist_ok=True)

    toml_path = pkg_dir / "gleam.toml"
    toml_text = 'name = "bench"\nversion = "1.0.0"\ntarget = "erlang"\n'
    if not toml_path.is_file() or toml_path.read_text(encoding="utf-8") != toml_text:
        toml_path.write_text(toml_text, encoding="utf-8")

    sync_sources(pkg_src, [Path(s).resolve() for s in args.sources])

    cmd = [
        "gleam",
        "compile-package",
        "--target",
        "erlang",
        "--package",
        str(pkg_dir),
        "--out",
        str(gout_dir),
        "--lib",
        str(glib_dir),
    ]
    if args.profile in ("check", "opt"):
        cmd.append("--no-beam")

    proc = subprocess.run(cmd)
    if proc.returncode != 0:
        return proc.returncode

    if args.profile == "check":
        return 0

    ebin_dir = gout_dir / "ebin"
    ebin_dir.mkdir(parents=True, exist_ok=True)

    if args.profile == "opt":
        art_dir = gout_dir / "_gleam_artefacts"
        inc_dir = gout_dir / "include"
        erls = sorted(art_dir.glob("*.erl"))
        to_compile: list[str] = []
        for erl in erls:
            beam = ebin_dir / f"{erl.stem}.beam"
            if (
                not args.incr
                or not same_profile
                or not beam.is_file()
                or beam.stat().st_mtime_ns < erl.stat().st_mtime_ns
            ):
                to_compile.append(str(erl))
        if to_compile:
            erlc_cmd = [
                "erlc",
                "+no_debug_info",
                "+inline",
                "-I",
                str(art_dir),
            ]
            if inc_dir.is_dir():
                erlc_cmd.extend(["-I", str(inc_dir)])
            erlc_cmd.extend(["-o", str(ebin_dir), *to_compile])
            eproc = subprocess.run(erlc_cmd)
            if eproc.returncode != 0:
                return eproc.returncode

    if args.out is not None:
        out = args.out.resolve()
        out.parent.mkdir(parents=True, exist_ok=True)
        with zipfile.ZipFile(out, "w") as archive:
            for beam in sorted(ebin_dir.glob("*.beam")):
                archive.write(beam, "ebin/" + beam.name)

        paths = {
            str(out) + ".ez": out,
            str(out) + ".otp": Path(os.environ["ROOTDIR"]),
            str(out) + ".erts": Path(os.environ["BINDIR"]),
        }
        for name, target in paths.items():
            link = Path(name)
            link.unlink(missing_ok=True)
            link.symlink_to(target.resolve())
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
