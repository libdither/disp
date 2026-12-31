#!/usr/bin/env python
"""Out-of-tree offline Dafny builder: Dafny resolve/verify/translate -> C# -> offline Roslyn csc.dll."""

from __future__ import annotations

import argparse
import hashlib
import json
import os
from pathlib import Path
import re
import shlex
import shutil
import subprocess
import sys

LANG_DIR = Path(__file__).resolve().parent
BENCH_STD_DFY = LANG_DIR / "BenchStd.dfy"
BENCH_STD_CS = LANG_DIR / "BenchStd.cs"

VERIFIED_BANNED_RES = [
    (re.compile(r"\bassume\b"), "assume statement is forbidden in verified profile"),
    (re.compile(r"\{:verify\s+false\}"), "{:verify false} is forbidden in verified profile"),
    (re.compile(r"\{:axiom\}"), "{:axiom} is forbidden in verified profile"),
    (re.compile(r"\{:extern\b"), "{:extern} is forbidden in verified profile"),
]


def file_digest(path: Path) -> str:
    return hashlib.blake2b(path.read_bytes(), digest_size=16).hexdigest()


def sig_hash(parts: list[str]) -> str:
    h = hashlib.blake2b(digest_size=16)
    for p in parts:
        h.update(p.encode("utf-8"))
        h.update(b"\0")
    return h.hexdigest()


def strip_dafny_comments(text: str) -> str:
    out: list[str] = []
    i = 0
    n = len(text)
    in_str = False
    in_block = False
    while i < n:
        ch = text[i]
        nxt = text[i + 1] if i + 1 < n else ""
        if in_block:
            if ch == "\n":
                out.append("\n")
                i += 1
            elif ch == "*" and nxt == "/":
                in_block = False
                i += 2
            else:
                i += 1
            continue
        if in_str:
            out.append(ch)
            if ch == "\\" and i + 1 < n:
                out.append(text[i + 1])
                i += 2
                continue
            if ch == '"':
                in_str = False
            i += 1
            continue
        if ch == '"':
            in_str = True
            out.append(ch)
            i += 1
            continue
        if ch == "/" and nxt == "*":
            in_block = True
            i += 2
            continue
        if ch == "/" and nxt == "/":
            while i < n and text[i] != "\n":
                i += 1
            continue
        out.append(ch)
        i += 1
    return "".join(out)


def check_verified_clean(sources: list[Path]) -> list[str]:
    errs: list[str] = []
    for src in sources:
        stripped = strip_dafny_comments(src.read_text(encoding="utf-8", errors="replace"))
        for lineno, line in enumerate(stripped.splitlines(), start=1):
            for rx, msg in VERIFIED_BANNED_RES:
                if rx.search(line):
                    errs.append(f"{src.name}:{lineno}: {msg}: {line.strip()[:80]}")
    return errs


def find_dafny_runtime_dll() -> Path:
    dafny_which = shutil.which("dafny")
    if not dafny_which:
        raise RuntimeError("dafny binary not found on PATH")
    dafny_path = Path(dafny_which).resolve()
    candidates = [
        dafny_path.parent.parent / "lib" / "Dafny" / "DafnyRuntime.dll",
        dafny_path.parent / "DafnyRuntime.dll",
    ]
    # Also inspect Nix wrapper script for exec path.
    try:
        text = dafny_path.read_text(encoding="utf-8", errors="replace")[:4096]
        m = re.search(r'exec\s+"([^"]+)/Dafny"', text)
        if m:
            candidates.insert(0, Path(m.group(1)) / "DafnyRuntime.dll")
    except OSError:
        pass
    for cand in candidates:
        if cand.is_file():
            return cand
    raise RuntimeError("could not locate DafnyRuntime.dll alongside dafny installation")


def find_dotnet_layout() -> tuple[str, Path, Path, Path]:
    """Locate (dotnet_exec, csc_dll, ref_dir, dotnet_root) without hardcoded store paths."""
    dotnet_which = shutil.which("dotnet")
    if not dotnet_which:
        raise RuntimeError("dotnet binary not found on PATH")
    dotnet_path = Path(dotnet_which)

    candidates: list[Path] = []
    env_root = os.environ.get("DOTNET_ROOT")
    if env_root:
        candidates.append(Path(env_root))
    resolved = dotnet_path.resolve()
    candidates.append(resolved.parent)

    try:
        head = resolved.read_bytes()[:4096]
        if head.startswith(b"#!"):
            text = head.decode("utf-8", errors="replace")
            for pat in (
                r"DOTNET_HOST_PATH=\$\{DOTNET_HOST_PATH-'([^']+)/dotnet'\}",
                r'exec\s+"([^"]+)/dotnet"',
            ):
                m = re.search(pat, text)
                if m:
                    candidates.append(Path(m.group(1)))
    except OSError:
        pass

    dotnet_root: Path | None = None
    for cand in candidates:
        if (cand / "sdk").is_dir() and (cand / "packs" / "Microsoft.NETCore.App.Ref").is_dir():
            dotnet_root = cand
            break

    if dotnet_root is None:
        proc = subprocess.run([str(dotnet_path), "--info"], capture_output=True, text=True, timeout=15)
        for line in proc.stdout.splitlines():
            if "Base Path:" in line:
                base = Path(line.split("Base Path:", 1)[1].strip())
                root = base.parent.parent
                if (root / "sdk").is_dir():
                    dotnet_root = root
                    break

    if dotnet_root is None:
        raise RuntimeError("could not locate DOTNET_ROOT containing sdk/ and packs/Microsoft.NETCore.App.Ref")

    csc_list = sorted((dotnet_root / "sdk").glob("*/Roslyn/bincore/csc.dll"))
    if not csc_list:
        raise RuntimeError(f"could not locate Roslyn csc.dll under {dotnet_root}/sdk")
    csc_dll = csc_list[-1]

    ref_dirs = sorted((dotnet_root / "packs" / "Microsoft.NETCore.App.Ref").glob("*/ref/net*"))
    if not ref_dirs:
        raise RuntimeError(f"could not locate Microsoft.NETCore.App.Ref under {dotnet_root}/packs")
    ref_dir = ref_dirs[-1]

    real_dotnet = dotnet_root / "dotnet"
    dotnet_exec = str(real_dotnet) if real_dotnet.is_file() else str(dotnet_path)
    return dotnet_exec, csc_dll, ref_dir, dotnet_root


def uses_bench_std(sources: list[Path]) -> bool:
    pat = re.compile(r"\bBench(?:IO|F64)\b")
    for s in sources:
        try:
            if pat.search(s.read_text(encoding="utf-8", errors="replace")):
                return True
        except OSError:
            pass
    return False


def write_refs_rsp(ref_dir: Path, dafny_rt: Path, rsp_path: Path) -> None:
    lines = [f'-r:"{p}"' for p in sorted(ref_dir.glob("*.dll"))]
    lines.append(f'-r:"{dafny_rt}"')
    content = "\n".join(lines) + "\n"
    if rsp_path.is_file():
        try:
            if rsp_path.read_text(encoding="utf-8") == content:
                return
        except OSError:
            pass
    rsp_path.parent.mkdir(parents=True, exist_ok=True)
    rsp_path.write_text(content, encoding="utf-8")


def sync_file(src: Path, dst: Path) -> None:
    if src.resolve() == dst.resolve():
        return
    dst.parent.mkdir(parents=True, exist_ok=True)
    if dst.is_file() and src.stat().st_size == dst.stat().st_size and file_digest(src) == file_digest(dst):
        return
    shutil.copy2(src, dst)


def main() -> int:
    ap = argparse.ArgumentParser(description="Out-of-tree offline Dafny builder")
    ap.add_argument("--build-dir", required=True)
    ap.add_argument("--out", default="")
    ap.add_argument("--check", action="store_true")
    ap.add_argument("--verify", action="store_true")
    ap.add_argument("--incr", action="store_true")
    ap.add_argument("--flags", default="")
    ap.add_argument("sources", nargs="+")
    args = ap.parse_args()

    dfy_sources = [Path(s).resolve() for s in args.sources if Path(s).suffix == ".dfy"]
    if not dfy_sources:
        print("build_dafny.py: no .dfy sources provided", file=sys.stderr)
        return 2

    if not args.check and not args.out:
        print("build_dafny.py: --out required when not using --check", file=sys.stderr)
        return 2

    if args.verify:
        errs = check_verified_clean(dfy_sources)
        if errs:
            for e in errs:
                print(f"build_dafny.py: {e}", file=sys.stderr)
            return 1

    build_dir = Path(args.build_dir).resolve()
    build_dir.mkdir(parents=True, exist_ok=True)
    home_dir = build_dir / "home"
    home_dir.mkdir(parents=True, exist_ok=True)

    env = os.environ.copy()
    env.setdefault("DOTNET_CLI_TELEMETRY_OPTOUT", "1")
    env.setdefault("DOTNET_NOLOGO", "1")
    env.setdefault("DOTNET_SKIP_FIRST_TIME_EXPERIENCE", "1")
    env.setdefault("DOTNET_EnableWriteXorExecute", "0")
    env.setdefault("DOTNET_EnableDiagnostics", "0")
    env["DOTNET_CLI_HOME"] = str(home_dir)
    env["HOME"] = str(home_dir)

    need_std = (not args.verify) and uses_bench_std(dfy_sources)
    dafny_inputs = ([BENCH_STD_DFY] if need_std else []) + dfy_sources
    flags = shlex.split(args.flags)

    state_path = build_dir / ("incr_check_state.json" if args.check else "incr_state.json")
    state: dict = {}
    if args.incr and state_path.is_file():
        try:
            loaded = json.loads(state_path.read_text(encoding="utf-8"))
            if isinstance(loaded, dict):
                state = loaded
        except (OSError, json.JSONDecodeError):
            pass

    src_sig = sig_hash(
        [
            "check" if args.check else "build",
            "verify" if args.verify else "noverify",
            "std" if need_std else "pure",
            *flags,
            *(f"{p}:{file_digest(p)}" for p in dafny_inputs),
        ]
    )

    if args.check:
        if args.incr and state.get("sig") == src_sig:
            return 0
        cmd = ["dafny", "verify" if args.verify else "resolve", "--cores:1"]
        if args.verify:
            cmd.append("--verification-time-limit:45")
        cmd.extend(str(p) for p in dafny_inputs)
        rc = subprocess.run(cmd, env=env).returncode
        if rc == 0 and args.incr:
            state_path.write_text(json.dumps({"sig": src_sig}), encoding="utf-8")
        return rc

    out_path = Path(args.out).resolve()
    app_dll = build_dir / "app.dll"
    dafny_rt = find_dafny_runtime_dll()
    sync_file(dafny_rt, build_dir / "DafnyRuntime.dll")

    if args.incr and state.get("sig") == src_sig and app_dll.is_file():
        sync_file(app_dll, out_path)
        return 0

    gen_prefix = build_dir / "gen"
    gen_cs = build_dir / "gen.cs"
    if gen_cs.exists():
        gen_cs.unlink()

    tcmd = ["dafny", "translate", "cs", "--cores:1", f"--output:{gen_prefix}"]
    if args.verify:
        tcmd.append("--verification-time-limit:45")
    else:
        tcmd.append("--no-verify")
    tcmd.extend(str(p) for p in dafny_inputs)

    tproc = subprocess.run(tcmd, env=env, capture_output=True, text=True)
    if tproc.stdout:
        sys.stdout.write(tproc.stdout)
    if tproc.stderr:
        sys.stderr.write(tproc.stderr)
    if tproc.returncode != 0:
        return tproc.returncode
    if args.verify:
        combined = (tproc.stdout or "") + "\n" + (tproc.stderr or "")
        if "did not attempt verification" in combined or "0 errors" not in combined:
            print("build_dafny.py: verified build did not report clean Z3 verification", file=sys.stderr)
            return 1
        if "Error:" in combined or "assume" in combined.lower():
            # Guard against silent axiom warnings slipping through.
            if "warning: the assumption" in combined.lower():
                print("build_dafny.py: assumption warning rejected in verified profile", file=sys.stderr)
                return 1

    if not gen_cs.is_file():
        print(f"build_dafny.py: expected generated C# file {gen_cs}", file=sys.stderr)
        return 1

    dotnet_exec, csc_dll, ref_dir, _ = find_dotnet_layout()
    refs_rsp = build_dir / "bcl_refs.rsp"
    write_refs_rsp(ref_dir, dafny_rt, refs_rsp)

    cs_files = [gen_cs]
    if need_std:
        cs_files.append(BENCH_STD_CS)

    csc_cmd = [
        dotnet_exec,
        str(csc_dll),
        "-nologo",
        "-deterministic",
        "-langversion:latest",
        "-nowarn:162,164,168,183,219,436,1717,1718",
        *flags,
        "-target:exe",
        f"-out:{app_dll}",
        f"@{refs_rsp}",
        *(str(p) for p in cs_files),
    ]
    rc = subprocess.run(csc_cmd, env=env).returncode
    if rc != 0:
        return rc

    sync_file(app_dll, out_path)
    if args.incr:
        state_path.write_text(json.dumps({"sig": src_sig}), encoding="utf-8")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
