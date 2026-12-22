#!/usr/bin/env python
"""Recreate earlier compiler inputs in a new scratch directory. Never patch the checkout."""

import argparse
import shutil
import subprocess
from pathlib import Path

from study import HERE, ROOT, read, require

PATCHES = HERE / "results"
REMOVE = {
    "ordered": ("share.disp", "share.test.disp"),
    "final": ("reify.test.disp",),
    "first": ("expose.disp", "observe.disp", "observe.test.disp", "selector.disp"),
}


def key(directory):
    return subprocess.check_output([directory / "scripts/compiler-key.sh"], cwd=directory, text=True).strip()


def recreate(dest, stage="first"):
    first = read(HERE / "results/first/holdout.json")["freeze"]["version"]["inputs"]
    final = read(HERE / "results/final/extension.json")["freeze"]["version"]["inputs"]
    ordered = read(HERE / "results/ordered/distance.json")["freeze"]["version"]["inputs"]
    current = read(HERE / "results/shared/reversed.json")["freeze"]["version"]["inputs"]
    require(key(ROOT) == current, "checkout differs from the measured compiler")
    require(not dest.is_relative_to(ROOT), "choose a scratch path outside the repository")
    dest.mkdir(parents=True)
    for folder in ("lib", "core", "scripts", "boot/disp-boot", "bench/transfer"):
        source = ROOT / folder
        for entry in source.rglob("*"):
            if not entry.is_file() or (
                not entry.name.endswith(".lock.json")
                and entry.suffix
                not in (
                    ".disp",
                    ".rs",
                    ".sh",
                    ".py",
                    ".md",
                    ".toml",
                    ".lock",
                )
            ):
                continue
            if "target" in entry.relative_to(source).parts:
                continue
            new = dest / entry.relative_to(ROOT)
            new.parent.mkdir(parents=True, exist_ok=True)
            shutil.copy2(entry, new)
    for phase, expected in [("ordered", ordered), ("final", final), ("first", first)]:
        for name in REMOVE[phase]:
            (dest / "lib/flywheel/derive" / name).unlink()
        patch = PATCHES / phase / "sources.patch"
        subprocess.run(["patch", "-s", "-p1", "-F0", "--batch", "-i", patch], cwd=dest, check=True)
        require(key(dest) == expected, f"could not reconstruct {phase} compiler")
        if stage == phase:
            if stage == "final":
                # The selector's retention control compares against these earlier subjects.
                results = dest / "bench/transfer/results/first"
                results.mkdir(parents=True, exist_ok=True)
                for suite in ("holdout", "confirmation"):
                    shutil.copy2(PATCHES / "first" / f"{suite}.json", results)
            print(f"Verified {stage} sources in {dest}")
            return


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("destination", type=Path)
    parser.add_argument("--stage", choices=["first", "final", "ordered"], default="first")
    args = parser.parse_args()
    recreate(args.destination.resolve(), args.stage)
