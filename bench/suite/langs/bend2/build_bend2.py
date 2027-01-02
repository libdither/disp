"""Compile one Bend module graph with build-local state."""
import argparse
import os
from pathlib import Path
import shutil
import subprocess


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("profile", choices=["check", "dev", "opt", "verified", "cuda"])
    parser.add_argument("build", type=Path)
    parser.add_argument("entry", type=Path)
    parser.add_argument("output", type=Path)
    args = parser.parse_args()
    build = args.build.resolve()
    build.mkdir(parents=True, exist_ok=True)
    os.environ.update(HOME=str(build), XDG_CACHE_HOME=str(build / "cache"), TMPDIR=str(build))
    bend = ["bend", args.entry.resolve()]
    if args.profile == "check":
        return subprocess.call([*bend, "--check-only"])
    if args.profile == "cuda":
        return subprocess.call([*bend, "-o", args.output.resolve()])
    if args.profile == "verified":
        os.environ["BENDTT"] = shutil.which("bendtt") or "bendtt"
        result = subprocess.call([*bend, "--verdict"])
        if result:
            return result
    source = build / "program.c"
    result = subprocess.call([*bend, "-o", source])
    if result:
        return result
    opt = "-O0" if args.profile == "dev" else "-O3"
    return subprocess.call(["clang", "-std=c11", opt, "-ffp-contract=off", source,
                            "-lpthread", "-lm", "-o", args.output])


if __name__ == "__main__":
    raise SystemExit(main())
