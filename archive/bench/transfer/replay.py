#!/usr/bin/env python
"""Use two measured histories verbatim with a compiler whose proof builder has changed."""

import argparse
import shutil
from pathlib import Path

import study
from audit import ledger
from study import read, require


def replay(directory, original, compiler):
    snapshot = read(original / "freeze.json")
    objects = ledger(snapshot)
    directory.mkdir(parents=True)
    shutil.copy2(compiler, directory / "disp")
    source = snapshot["version"]
    version = study.version(directory)
    for field in ("protocol", "runner", "training"):
        require(source[field] == version[field], f"different {field}")
    store = directory / "store"
    store.mkdir()
    for key, data in objects.items():
        require((original / "store" / key).read_bytes() == data, "original ledger changed")
        (store / key).write_bytes(data)
    lines, _ = study.optimize(directory, store, ["--info"])
    require(study.fields(lines[-1]) == snapshot["active"], "changed active rules")
    study.save(directory / "freeze.json", dict(snapshot, version=version, trained_with=source))
    study.verify(directory)
    print(lines[-1])


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("original", type=Path)
    parser.add_argument("destination", type=Path)
    parser.add_argument("--compiler", type=Path, required=True)
    args = parser.parse_args()
    replay(args.destination.resolve(), args.original.resolve(), args.compiler)
    replay(args.destination.resolve() / "extended", args.original.resolve() / "extended", args.compiler)
