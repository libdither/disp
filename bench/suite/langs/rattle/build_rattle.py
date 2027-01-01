"""Compile one Rattle crate with the prebuilt interface and proof bundles."""
import argparse
import json
import os
import shutil
import subprocess
import sys
from pathlib import Path


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--profile", required=True, choices=["check", "dev", "opt", "verified"])
    parser.add_argument("--build-dir", type=Path, required=True)
    parser.add_argument("--out", type=Path)
    parser.add_argument("src", type=Path)
    args = parser.parse_args()
    src = args.src.resolve()
    build = args.build_dir.resolve()
    out = args.out.resolve() if args.out else build / "bench"
    cache = Path(os.environ.get("XDG_CACHE_HOME") or Path.home() / ".cache")
    root = Path(os.environ.get("RATTLE_TOOLCHAIN_DIR") or cache / "disp-rattle-toolchain").resolve()
    compiler = root / "bin/rattle"
    fast = root / "stdlib-fast"
    proved = root / "stdlib-proved"
    if not compiler.is_file():
        parser.error("set RATTLE_TOOLCHAIN_DIR to the bootstrapped Rattle toolchain")
    if build.is_relative_to(root) or out.is_relative_to(root):
        parser.error("the build directory and output must be outside the toolchain")
    build.mkdir(parents=True, exist_ok=True)
    crates = json.loads((proved / "manifest.json").read_text())
    order = crates["stdlib_order"]

    def run(step, output, *flags):
        threads = "2" if step in ("theorem", "verdict") else "1"
        # Rattle puts proof caches next to its output, including for external --out paths.
        local = output if output.is_relative_to(build) else build / "bench"
        Path(f"{local}.cache").mkdir(exist_ok=True)
        cmd = [compiler, step, "--crate-name", "bench", "--output", local,
               "--threads", threads, *flags]
        rc = subprocess.run(cmd, cwd=build, check=False).returncode
        if rc:
            sys.exit(rc if rc > 0 else 128 - rc)
        if local != output:
            shutil.move(local, output)

    interfaces = []
    for name in ("core", "std"):
        interfaces.extend(["--interface", fast / f"{name}.rti",
                           "--codegen-interface", fast / f"{name}.rtc"])

    if args.profile == "check":
        run("interface", build / "bench.rti", *interfaces, src)
        # Interface extraction alone omits type and borrow checks inside bodies.
        run("mir", build / "bench.mir", *interfaces, src)
        return
    if args.profile == "dev":
        run("build", out, "--unproved", *[f"{name}={fast}/{name}.rti" for name in order],
            f"bench={src},core,std")
        return

    def logic(prefix):
        flags = ["--logic-hashes", proved / f"{prefix}logic.hashes",
                 "--checked-logic", proved / f"checked_{prefix}logic"]
        for name in crates["linux_libs" if prefix else "logic_libs"]:
            flags.extend(["--logic", f"{name}={root}/logic-src/{name}/src"])
        return flags

    annotations = []
    for folder, flag in (("specs", "--spec"), ("proofs", "--antt")):
        base = src.parent / folder
        files = sorted(base.rglob("*.antt"))
        if args.profile == "verified" and (src.suffix != ".rt" or not files):
            parser.error(f"verified builds require a .rt entry and {folder}/*.antt")
        for path in files:
            annotations.extend([flag, f"{path.relative_to(base)}={path}"])

    theorem = build / "bench.theorem"
    run("theorem", theorem, *logic(""), *interfaces,
        *[x for name in order for x in ("--contracts", proved / f"{name}.contracts")],
        *annotations, "--untracked", src)
    run("verdict", out, *logic("linux_"), "-O3", "--whole-program",
        *[x for name in order for x in ("--bodies", fast / f"{name}.rtb")],
        *[proved / f"{name}.theorem" for name in order], theorem)


if __name__ == "__main__":
    main()
