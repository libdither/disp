#!/usr/bin/env python
"""Compile against the SDK's reference pack and FSharp.Core without a restore."""

import json
from pathlib import Path
import shutil
import subprocess
import sys


def main():
    profile, output, *sources = sys.argv[1:]
    out = Path(output)
    dotnet = Path(shutil.which("dotnet"))
    root = dotnet.parent.parent / "share" / "dotnet"
    if not (root / "sdk").is_dir():
        root = dotnet.resolve().parent
    fsharp = max(root.glob("sdk/10.*/FSharp"))
    refs = max(root.glob("packs/Microsoft.NETCore.App.Ref/10.*/ref/net10.0"))
    core = fsharp / "FSharp.Core.dll"
    dll = Path(output + ".dll")
    flags = {
        "check": ["--refonly"],
        "dev": ["--debug:portable", "--optimize-"],
        "opt": ["--optimize+"],
    }
    cmd = [
        dotnet, fsharp / "fsc.dll", "--nologo", "--targetprofile:netcore",
        "--target:exe", "--noframework", "--simpleresolution", "--deterministic+",
        *flags[profile], f"--out:{dll}", f"-r:{core}",
        *(f"-r:{ref}" for ref in sorted(refs.glob("*.dll"))), *sources,
    ]
    result = subprocess.run(cmd)
    if result.returncode or profile == "check":
        return result.returncode

    # Keep the harness size target and dotnet's required .dll name in sync.
    out.unlink(missing_ok=True)
    out.hardlink_to(dll)
    runtime = {"tfm": "net10.0", "framework": {"name": "Microsoft.NETCore.App", "version": "10.0.0"}}
    Path(output + ".runtimeconfig.json").write_text(json.dumps({"runtimeOptions": runtime}))
    local_core = out.parent / core.name
    if not local_core.exists():
        local_core.symlink_to(core)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
