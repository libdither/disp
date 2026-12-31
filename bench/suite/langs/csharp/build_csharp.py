#!/usr/bin/env python
"""Out-of-tree offline cold and incremental C# builder using Roslyn csc.dll."""

from __future__ import annotations

import argparse
import hashlib
import json
import os
from pathlib import Path
import platform
import re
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

    # NixOS wraps dotnet in a bash script exporting DOTNET_HOST_PATH or exec'ing the real binary.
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


def find_nativeaot_layout(dotnet_root: Path) -> tuple[Path, Path, Path, str]:
    """Locate (ilc_bin, naot_native_dir, naot_lib_dir, ilc_arch) for offline NativeAOT."""
    machine = platform.machine().lower()
    if machine in ("x86_64", "amd64"):
        rid, ilc_arch = "linux-x64", "x64"
    elif machine in ("aarch64", "arm64"):
        rid, ilc_arch = "linux-arm64", "arm64"
    else:
        raise RuntimeError(f"unsupported architecture for NativeAOT: {machine}")

    ilc_list = sorted((dotnet_root / "packs" / f"runtime.{rid}.Microsoft.DotNet.ILCompiler").glob("*/tools/ilc"))
    if not ilc_list:
        raise RuntimeError(f"could not locate ILCompiler ilc under {dotnet_root}/packs")
    ilc_bin = ilc_list[-1]

    pack_list = sorted((dotnet_root / "packs" / f"Microsoft.NETCore.App.Runtime.NativeAOT.{rid}").glob(f"*/runtimes/{rid}"))
    if not pack_list:
        raise RuntimeError(f"could not locate NativeAOT runtime pack for {rid} under {dotnet_root}/packs")
    pack_dir = pack_list[-1]
    naot_native = pack_dir / "native"
    lib_list = sorted((pack_dir / "lib").glob("net*"))
    if not lib_list:
        raise RuntimeError(f"could not locate NativeAOT BCL assemblies under {pack_dir}/lib")
    return ilc_bin, naot_native, lib_list[-1], ilc_arch


def run_nativeaot(
    dotnet_root: Path,
    app_dll: Path,
    out_path: Path,
    build_dir: Path,
    *,
    aot_mode: str,
    local_libs: list[Path],
    env: dict[str, str],
) -> int:
    ilc_bin, naot_native, naot_lib, ilc_arch = find_nativeaot_layout(dotnet_root)
    obj_path = build_dir / "app.o"
    rsp_path = build_dir / "ilc.rsp"

    rsp_lines = [
        str(app_dll),
        f"-o:{obj_path}",
        "--targetos:linux",
        f"--targetarch:{ilc_arch}",
        "--dehydrate",
        "--resilient",
        "--generateunmanagedentrypoints:System.Private.CoreLib,HIDDEN",
        "--initassembly:System.Private.CoreLib",
        "--initassembly:System.Private.StackTraceMetadata",
        "--initassembly:System.Private.TypeLoader",
        "--initassembly:System.Private.Reflection.Execution",
        "--directpinvoke:System.Native",
        "--directpinvoke:System.Globalization.Native",
        "--directpinvoke:System.IO.Compression.Native",
        "--directpinvoke:System.Net.Security.Native",
        "--directpinvoke:System.Security.Cryptography.Native.OpenSsl",
        "--feature:System.Globalization.Invariant=true",
        "--feature:System.Diagnostics.Tracing.EventSource.IsSupported=false",
        "--feature:System.Diagnostics.Debugger.IsSupported=false",
        "--feature:System.Resources.UseSystemResourceKeys=true",
    ]
    if aot_mode == "opt":
        rsp_lines.append("-O")
    elif aot_mode == "max":
        rsp_lines.extend(["-O", "--Ot", "--instruction-set:native", "--methodbodyfolding:all"])

    for lib in local_libs:
        rsp_lines.append(f"-r:{lib}")
    for dll in sorted(naot_native.glob("*.dll")):
        rsp_lines.append(f"-r:{dll}")
    for dll in sorted(naot_lib.glob("*.dll")):
        rsp_lines.append(f"-r:{dll}")

    rsp_path.write_text("\n".join(rsp_lines) + "\n", encoding="utf-8")
    rc = subprocess.run([str(ilc_bin), f"@{rsp_path}"], env=env).returncode
    if rc != 0:
        return rc

    cc_bin = shutil.which("gcc") or shutil.which("cc") or shutil.which("clang")
    if not cc_bin:
        print("build_csharp.py: C linker (gcc/cc/clang) not found on PATH for NativeAOT", file=sys.stderr)
        return 2

    runtime_gc = "libRuntime.ServerGC.a" if aot_mode == "max" else "libRuntime.WorkstationGC.a"
    native_archives = [
        naot_native / "libbootstrapper.o",
        naot_native / runtime_gc,
        naot_native / "libeventpipe-disabled.a",
    ]
    vxsort = naot_native / "libRuntime.VxsortEnabled.a"
    if vxsort.is_file():
        native_archives.append(vxsort)
    native_archives.extend(
        [
            naot_native / "libstandalonegc-disabled.a",
            naot_native / "libSystem.Native.a",
            naot_native / "libSystem.IO.Compression.Native.a",
            naot_native / "libSystem.Net.Security.Native.a",
            naot_native / "libSystem.Security.Cryptography.Native.OpenSsl.a",
            naot_native / "libaotminipal.a",
            naot_native / "libstdc++compat.a",
        ]
    )

    out_path.parent.mkdir(parents=True, exist_ok=True)
    link_cmd = [
        cc_bin,
        str(obj_path),
        *(str(p) for p in native_archives if p.is_file()),
        "-Wl,--discard-all",
        "-Wl,--gc-sections",
        "-Wl,--as-needed",
    ]
    if aot_mode != "dev":
        link_cmd.append("-Wl,--strip-debug")
    link_cmd.extend(
        [
            "-Wl,-z,relro",
            "-Wl,-z,now",
            "-Wl,--eh-frame-hdr",
            "-pie",
            "-pthread",
            "-ldl",
            "-lm",
            "-lrt",
            "-o",
            str(out_path),
        ]
    )
    return subprocess.run(link_cmd, env=env).returncode


def write_refs_rsp(ref_dir: Path, rsp_path: Path) -> None:
    lines = [f'-r:"{p}"' for p in sorted(ref_dir.glob("*.dll"))]
    content = "\n".join(lines) + "\n"
    if rsp_path.is_file():
        try:
            if rsp_path.read_text(encoding="utf-8") == content:
                return
        except OSError:
            pass
    rsp_path.parent.mkdir(parents=True, exist_ok=True)
    rsp_path.write_text(content, encoding="utf-8")


def sync_out_copy(app_dll: Path, out_path: Path) -> None:
    if app_dll.resolve() == out_path.resolve():
        return
    out_path.parent.mkdir(parents=True, exist_ok=True)
    shutil.copy2(app_dll, out_path)


def run_csc(
    dotnet_exec: str,
    csc_dll: Path,
    refs_rsp: Path,
    flags: list[str],
    target: str,
    out_dll: Path,
    sources: list[Path],
    *,
    extra_refs: list[Path] | None = None,
    refout: Path | None = None,
    env: dict[str, str],
) -> int:
    out_dll.parent.mkdir(parents=True, exist_ok=True)
    cmd = [
        dotnet_exec,
        str(csc_dll),
        "-nologo",
        "-deterministic",
        "-langversion:latest",
        *flags,
        f"-target:{target}",
        f"-out:{out_dll}",
        f"@{refs_rsp}",
    ]
    if refout is not None:
        refout.parent.mkdir(parents=True, exist_ok=True)
        cmd.append(f"-refout:{refout}")
    for r in extra_refs or []:
        cmd.append(f"-r:{r}")
    cmd.extend(str(s) for s in sources)
    return subprocess.run(cmd, env=env).returncode


def main() -> int:
    ap = argparse.ArgumentParser(description="Out-of-tree Roslyn C# builder")
    ap.add_argument("--build-dir", required=True)
    ap.add_argument("--out", default="")
    ap.add_argument("--check", action="store_true")
    ap.add_argument("--incr", action="store_true")
    ap.add_argument("--flags", default="")
    ap.add_argument("--aot", action="store_true")
    ap.add_argument("--aot-mode", choices=["dev", "opt", "max"], default="opt")
    ap.add_argument("sources", nargs="+")
    args = ap.parse_args()

    cs_sources = [Path(s).resolve() for s in args.sources if Path(s).suffix == ".cs"]
    if not cs_sources:
        print("build_csharp.py: no .cs sources provided", file=sys.stderr)
        return 2

    if not args.check and not args.out:
        print("build_csharp.py: --out required when not using --check", file=sys.stderr)
        return 2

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

    dotnet_exec, csc_dll, ref_dir, dotnet_root = find_dotnet_layout()
    refs_rsp = build_dir / "bcl_refs.rsp"
    write_refs_rsp(ref_dir, refs_rsp)
    flags = shlex.split(args.flags)

    out_dir = (build_dir / "check_out") if args.check else build_dir
    app_dll = out_dir / "app.dll"

    # Cold build (or single-file non-incremental): single fast Roslyn invocation producing standalone app.dll.
    if not args.incr:
        rc = run_csc(dotnet_exec, csc_dll, refs_rsp, flags, "exe", app_dll, cs_sources, env=env)
        if rc != 0:
            return rc
        if not args.check:
            out_path = Path(args.out).resolve()
            if args.aot:
                return run_nativeaot(
                    dotnet_root, app_dll, out_path, build_dir, aot_mode=args.aot_mode, local_libs=[], env=env
                )
            sync_out_copy(app_dll, out_path)
        return 0

    # Incremental build: per-module libraries with Roslyn -refout API hashing so leaf/body edits
    # recompile only modified modules while keeping ABI changes sound.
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

    flags_key = f"{'aot:' + args.aot_mode + ' ' if args.aot else ''}{' '.join(flags)}"
    if state.get("flags") != flags_key:
        state = {"flags": flags_key, "units": {}, "out_sig": ""}

    units: dict[str, str] = state.get("units") if isinstance(state.get("units"), dict) else {}
    state_dirty = False

    local_libs: list[Path] = []
    if len(cs_sources) == 1:
        src = cs_sources[0]
        key = str(src)
        usig = sig_hash(["single", flags_key, key, file_digest(src)])
        if not app_dll.is_file() or units.get(key) != usig:
            rc = run_csc(dotnet_exec, csc_dll, refs_rsp, flags, "exe", app_dll, [src], env=env)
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
                rc = run_csc(
                    dotnet_exec,
                    csc_dll,
                    refs_rsp,
                    flags,
                    "library",
                    mod_dll,
                    [src],
                    extra_refs=upstream_ref_paths,
                    refout=mod_ref,
                    env=env,
                )
                if rc != 0:
                    units.pop(key, None)
                    state["units"] = units
                    state_path.write_text(json.dumps(state), encoding="utf-8")
                    return rc
                units[key] = usig
                state_dirty = True
            local_libs.append(mod_dll)
            upstream_ref_paths.append(mod_ref)
            upstream_ref_digests.append(f"{mod_ref.name}:{file_digest(mod_ref)}")

        ekey = str(entry_src)
        esig = sig_hash(["exe", flags_key, ekey, file_digest(entry_src), *upstream_ref_digests])
        if not app_dll.is_file() or units.get(ekey) != esig:
            rc = run_csc(
                dotnet_exec,
                csc_dll,
                refs_rsp,
                flags,
                "exe",
                app_dll,
                [entry_src],
                extra_refs=upstream_ref_paths,
                env=env,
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
        osig = sig_hash([str(out_path), flags_key, file_digest(app_dll), *(file_digest(p) for p in local_libs)])
        if not out_path.is_file() or state.get("out_sig") != osig:
            if args.aot:
                rc = run_nativeaot(
                    dotnet_root, app_dll, out_path, build_dir, aot_mode=args.aot_mode, local_libs=local_libs, env=env
                )
                if rc != 0:
                    return rc
            else:
                sync_out_copy(app_dll, out_path)
            state["out_sig"] = osig
            state_dirty = True

    if state_dirty:
        state["flags"] = flags_key
        state["units"] = units
        state_path.write_text(json.dumps(state), encoding="utf-8")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
