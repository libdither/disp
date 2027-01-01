#!/usr/bin/env python
"""Out-of-tree cold and incremental Omega v0.1.0 builder."""

from __future__ import annotations

import argparse
import hashlib
import json
import os
from pathlib import Path
import platform
import shutil
import subprocess
import sys


def host_omega_target() -> str:
    m = platform.machine().lower()
    if m in ("aarch64", "arm64"):
        return "linux_arm64"
    return "linux_x86_64"


def sig_hash(parts: list[str]) -> str:
    h = hashlib.blake2b(digest_size=16)
    for p in parts:
        h.update(p.encode("utf-8"))
        h.update(b"\0")
    return h.hexdigest()


def write_if_changed(path: Path, text: str) -> None:
    if path.is_file():
        try:
            if path.read_text(encoding="utf-8") == text:
                return
        except OSError:
            pass
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(text, encoding="utf-8")


def copy_if_changed(src: Path, dst: Path) -> None:
    data = src.read_bytes()
    if dst.is_file():
        try:
            if dst.read_bytes() == data:
                return
        except OSError:
            pass
    dst.parent.mkdir(parents=True, exist_ok=True)
    dst.write_bytes(data)


def generate_build_omg(entry_rel: str, target: str) -> str:
    return (
        f"use {entry_rel} as app;\n"
        "use {omega}/build/dependency.omg;\n"
        "use {omega}/language/core/authority/process_authority.omg as streams;\n"
        "use {system}/virtual_memory/virtual_memory.omg as vm;\n"
        "\n"
        "machine build(\n"
        "    builder: @mutable BuildPlan\n"
        ") {\n"
        '    builder.product = BuildProduct::Application { name: "bench_app" };\n'
        "    let allowed: [BoundaryServiceReference; 4] = [\n"
        "        Build::service::<|streams|::StandardInput>(builder),\n"
        "        Build::service::<|streams|::StandardOutput>(builder),\n"
        "        Build::service::<|streams|::ProcessArguments>(builder),\n"
        "        Build::service::<|vm|::OsPageMemory>(builder)\n"
        "    ];\n"
        '    let system: DependencyDescription = |dependency|::from_source(Source::Bundled { name: "system" });\n'
        "    _ = |dependency|::add(builder, system, @allowed[..]);\n"
        f"    Build::bind(builder, {target}::ProgramEntry, |app|::main);\n"
        "}\n"
    )


def main() -> int:
    ap = argparse.ArgumentParser(description="Out-of-tree Omega builder")
    ap.add_argument("--build-dir", required=True)
    ap.add_argument("--src-dir", default="")
    ap.add_argument("--entry", default="")
    ap.add_argument("--out", default="")
    ap.add_argument("--check", action="store_true")
    ap.add_argument("--no-opt", action="store_true")
    ap.add_argument("--verified", action="store_true")
    ap.add_argument("--incr", action="store_true")
    ap.add_argument("sources", nargs="+")
    args = ap.parse_args()

    build_dir = Path(args.build_dir).resolve()
    pkg_dir = build_dir / "omega_pkg"
    omega_out_dir = build_dir / "omega_out"
    pkg_dir.mkdir(parents=True, exist_ok=True)
    omega_out_dir.mkdir(parents=True, exist_ok=True)
    state_path = build_dir / "omega_incr_state.json"

    omg_sources = [Path(s).resolve() for s in args.sources if Path(s).suffix == ".omg"]
    if not omg_sources:
        print("build_omega.py: no .omg sources provided", file=sys.stderr)
        return 2

    src_dir = Path(args.src_dir).resolve() if args.src_dir else omg_sources[0].parent
    target = host_omega_target()

    # Stage sources into pkg_dir preserving relative paths.
    staged_rels: list[str] = []
    has_authored_build = False
    src_digests: list[str] = []
    for src in sorted(omg_sources, key=lambda p: str(p)):
        try:
            rel = src.relative_to(src_dir)
        except ValueError:
            rel = Path(src.name)
        rel_posix = rel.as_posix()
        dst = pkg_dir / rel
        copy_if_changed(src, dst)
        staged_rels.append(rel_posix)
        if rel_posix == "build.omg":
            has_authored_build = True
        dig = hashlib.blake2b(src.read_bytes(), digest_size=16).hexdigest()
        src_digests.append(f"{rel_posix}:{dig}")

    # Determine entry relative path.
    entry_rel = ""
    if args.entry:
        ep = Path(args.entry).resolve()
        try:
            entry_rel = ep.relative_to(src_dir).as_posix()
        except ValueError:
            entry_rel = ep.name
    if not entry_rel or entry_rel not in staged_rels:
        if "main.omg" in staged_rels:
            entry_rel = "main.omg"
        else:
            entry_rel = staged_rels[0]

    build_omg_path = pkg_dir / "build.omg"
    if not has_authored_build:
        build_text = generate_build_omg(entry_rel, target)
        write_if_changed(build_omg_path, build_text)
        src_digests.append(
            "build.omg:" + hashlib.blake2b(build_text.encode("utf-8"), digest_size=16).hexdigest()
        )

    mode = "check" if args.check else ("verified" if args.verified else ("dev" if args.no_opt else "opt"))
    sig = sig_hash(["omega", mode, target, *src_digests])

    state: dict = {}
    if args.incr and state_path.is_file():
        try:
            loaded = json.loads(state_path.read_text(encoding="utf-8"))
            if isinstance(loaded, dict):
                state = loaded
        except (OSError, json.JSONDecodeError):
            pass

    if args.check:
        if args.incr and state.get("check_sig") == sig:
            return 0
        cmd = ["omega", "--check", str(build_omg_path)]
        res = subprocess.run(cmd, cwd=pkg_dir)
        if res.returncode != 0:
            state.pop("check_sig", None)
            if args.incr:
                state_path.write_text(json.dumps(state), encoding="utf-8")
            return res.returncode
        if args.incr:
            state["check_sig"] = sig
            state_path.write_text(json.dumps(state), encoding="utf-8")
        return 0

    if not args.out:
        print("build_omega.py: --out required when not using --check", file=sys.stderr)
        return 2

    out_path = Path(args.out).resolve()
    if args.incr and state.get("build_sig") == sig and out_path.is_file():
        return 0

    cmd = [
        "omega",
        "build",
        "--offline",
        "--target",
        target,
        "--build-dir",
        str(omega_out_dir),
    ]
    if args.no_opt:
        cmd.append("--no-opt")
    if args.verified:
        cmd.extend([
            "--validator",
            "TargetOperationCorrespondence",
            "--validator",
            "FixedFrameCorrespondence",
        ])
    cmd.append(str(build_omg_path))

    res = subprocess.run(cmd, cwd=pkg_dir)
    if res.returncode != 0:
        state.pop("build_sig", None)
        if args.incr:
            state_path.write_text(json.dumps(state), encoding="utf-8")
        return res.returncode

    produced = omega_out_dir / "omega-program"
    if not produced.is_file():
        print(f"build_omega.py: expected native binary at {produced}", file=sys.stderr)
        return 1

    out_path.parent.mkdir(parents=True, exist_ok=True)
    shutil.copy2(produced, out_path)
    os.chmod(out_path, 0o755)

    if args.incr:
        state["build_sig"] = sig
        state_path.write_text(json.dumps(state), encoding="utf-8")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
