#!/usr/bin/env python
"""Out-of-tree cold and incremental Mono C# builder using Mono's Roslyn csc."""

from __future__ import annotations

import argparse
import hashlib
import json
from pathlib import Path
import shlex
import shutil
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


def sync_out_copy(app_exe: Path, out_path: Path) -> None:
    if app_exe.resolve() == out_path.resolve():
        return
    out_path.parent.mkdir(parents=True, exist_ok=True)
    shutil.copy2(app_exe, out_path)


def run_mono_csc(
    csc_bin: str,
    flags: list[str],
    target: str,
    out_file: Path,
    sources: list[Path],
    *,
    extra_refs: list[Path] | None = None,
    refout: Path | None = None,
) -> int:
    out_file.parent.mkdir(parents=True, exist_ok=True)
    cmd = [
        csc_bin,
        "-nologo",
        "-deterministic",
        "-langversion:latest",
        "-r:System.Numerics.dll",
        *flags,
        f"-target:{target}",
        f"-out:{out_file}",
    ]
    if refout is not None:
        refout.parent.mkdir(parents=True, exist_ok=True)
        cmd.append(f"-refout:{refout}")
    for r in extra_refs or []:
        cmd.append(f"-r:{r}")
    cmd.extend(str(s) for s in sources)
    return subprocess.run(cmd).returncode


def main() -> int:
    ap = argparse.ArgumentParser(description="Out-of-tree Mono C# builder")
    ap.add_argument("--build-dir", required=True)
    ap.add_argument("--out", default="")
    ap.add_argument("--check", action="store_true")
    ap.add_argument("--incr", action="store_true")
    ap.add_argument("--flags", default="")
    ap.add_argument("sources", nargs="+")
    args = ap.parse_args()

    cs_sources = [Path(s).resolve() for s in args.sources if Path(s).suffix == ".cs"]
    if not cs_sources:
        print("build_mono.py: no .cs sources provided", file=sys.stderr)
        return 2

    if not args.check and not args.out:
        print("build_mono.py: --out required when not using --check", file=sys.stderr)
        return 2

    csc_bin = shutil.which("csc")
    if not csc_bin:
        print("build_mono.py: Mono csc not found on PATH", file=sys.stderr)
        return 2

    build_dir = Path(args.build_dir).resolve()
    build_dir.mkdir(parents=True, exist_ok=True)
    flags = shlex.split(args.flags)

    out_dir = (build_dir / "check_out") if args.check else build_dir
    app_exe = out_dir / "app.exe"

    if not args.incr:
        rc = run_mono_csc(csc_bin, flags, "exe", app_exe, cs_sources)
        if rc != 0:
            return rc
        if not args.check:
            sync_out_copy(app_exe, Path(args.out).resolve())
        return 0

    refs_dir = out_dir / "ref_asms"
    state_path = build_dir / ("incr_check_state.json" if args.check else "incr_state.json")
    state: dict = {"flags": "", "units": {}, "out_sig": ""}
    if state_path.is_file():
        try:
            loaded = json.loads(state_path.read_text(encoding="utf-8"))
            if isinstance(loaded, dict):
                state.update(loaded)
        except (OSError, json.JSONDecodeError):
            pass

    flags_key = " ".join(flags)
    if state.get("flags") != flags_key:
        state = {"flags": flags_key, "units": {}, "out_sig": ""}

    units: dict[str, str] = state.get("units") if isinstance(state.get("units"), dict) else {}
    state_dirty = False

    if len(cs_sources) == 1:
        src = cs_sources[0]
        key = str(src)
        usig = sig_hash(["single", flags_key, key, file_digest(src)])
        if not app_exe.is_file() or units.get(key) != usig:
            rc = run_mono_csc(csc_bin, flags, "exe", app_exe, [src])
            if rc != 0:
                units.pop(key, None)
                state["units"] = units
                state_path.write_text(json.dumps(state), encoding="utf-8")
                return rc
            units[key] = usig
            state_dirty = True
    else:
        lib_sources = cs_sources[:-1]
        entry_src = cs_sources[-1]
        upstream_ref_paths: list[Path] = []
        upstream_ref_digests: list[str] = []

        for src in lib_sources:
            key = str(src)
            mod_dll = out_dir / f"{src.stem}.dll"
            mod_ref = refs_dir / f"{src.stem}.ref.dll"
            src_dig = file_digest(src)
            usig = sig_hash(["lib", flags_key, key, src_dig, *upstream_ref_digests])
            if not mod_dll.is_file() or not mod_ref.is_file() or units.get(key) != usig:
                rc = run_mono_csc(
                    csc_bin,
                    flags,
                    "library",
                    mod_dll,
                    [src],
                    extra_refs=upstream_ref_paths,
                    refout=mod_ref,
                )
                if rc != 0:
                    units.pop(key, None)
                    state["units"] = units
                    state_path.write_text(json.dumps(state), encoding="utf-8")
                    return rc
                units[key] = usig
                state_dirty = True
            upstream_ref_paths.append(mod_ref)
            upstream_ref_digests.append(f"{mod_ref.name}:{file_digest(mod_ref)}")

        ekey = str(entry_src)
        esig = sig_hash(["exe", flags_key, ekey, file_digest(entry_src), *upstream_ref_digests])
        if not app_exe.is_file() or units.get(ekey) != esig:
            rc = run_mono_csc(
                csc_bin,
                flags,
                "exe",
                app_exe,
                [entry_src],
                extra_refs=upstream_ref_paths,
            )
            if rc != 0:
                units.pop(ekey, None)
                state["units"] = units
                state_path.write_text(json.dumps(state), encoding="utf-8")
                return rc
            units[ekey] = esig
            state_dirty = True

    if not args.check:
        out_path = Path(args.out).resolve()
        osig = sig_hash([str(out_path), file_digest(app_exe)])
        if not out_path.is_file() or state.get("out_sig") != osig:
            sync_out_copy(app_exe, out_path)
            state["out_sig"] = osig
            state_dirty = True

    if state_dirty:
        state["flags"] = flags_key
        state["units"] = units
        state_path.write_text(json.dumps(state), encoding="utf-8")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
