#!/usr/bin/env python
"""Build an out-of-tree OTP code archive and expose runtime paths to beam.smp."""

import os
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import zipfile


def main():
    profile, output, *sources = sys.argv[1:]
    out = Path(output)
    flags = ["--no-debug-info", "--no-docs"] if profile == "opt" else []
    compiler = Path(shutil.which("elixirc"))
    with tempfile.TemporaryDirectory(dir=out.parent) as tmp:
        result = subprocess.run([compiler, *flags, "-o", tmp, *sources])
        if result.returncode:
            return result.returncode
        with zipfile.ZipFile(out, "w") as archive:
            for beam in sorted(Path(tmp).glob("*.beam")):
                archive.write(beam, "ebin/" + beam.name)

    # OTP's archive loader requires an .ez extension.
    paths = {
        output + ".ez": out,
        output + ".otp": os.environ["ROOTDIR"],
        output + ".erts": os.environ["BINDIR"],
        output + ".elixir": compiler.parent.parent / "lib/elixir/lib/elixir/ebin",
    }
    for name, target in paths.items():
        link = Path(name)
        link.unlink(missing_ok=True)
        link.symlink_to(Path(target).resolve())
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
