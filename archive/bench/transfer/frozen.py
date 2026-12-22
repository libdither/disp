#!/usr/bin/env python
"""Restore the measured compiler inputs in scratch, including changes absent from its base commit."""

import argparse
import gzip
import hashlib
import io
import os
import shutil
import subprocess
import tarfile
import tempfile
from contextlib import contextmanager
from pathlib import Path

from study import HERE, ROOT, read, require

REPO = Path(os.environ.get("DISP_TRANSFER_SOURCE", ROOT))
BASE = "4e1c06b993cb3bec3fc7ab8d6d3eaadf97d04db9"
DELTA = "98874898439fb9a8d97c07ded4787e73870aa681ba09372b964c5fc83b74c064"
ARCHIVE = HERE / "results/shared"
INDEX = ".measured-library"
PROOF_BASE = "47d8c2c8ac1eb775a4cdb0bfb98bade6f532d018"
LAYERS = {
    "shared": ("shared/sources.patch.gz", DELTA),
    "proof": ("proof.patch.gz", "666776245bf0c7fb66a71f926e716d7e7c6e53d76a02643d92f7d206ba945d5e"),
    "condition": ("condition.patch.gz", "9dbaefc91b49790edba829389ff6c2731794796e04bf58d57c380371018e2851"),
    "private": ("private.patch.gz", "07f52f0bee54bb6f0b51740cb7297d8042037333bc7a82a96e9d2f6efdfa172d"),
    "compose": ("compose.patch.gz", "936c3ed081ae7968ed0cec6185e83fa2534bc27147c1961535a1b4e646ad262a"),
    "inline": ("inline.patch.gz", "941425ab7ca18124040f23d3b77ad4098a5c2cfcc60926bbcc252d5e8522e28e"),
    "chain": ("chain.patch.gz", "06e364bbef0ad60841d65b68bd974a0dc5473c6e4e372abbf2049bbe65ae9c93"),
    "helpers": ("helpers.patch.gz", "6c9fed4ec0a7ac367f445e6fe0488babac2d398eefbd6dafa8af3eb4cc492fbf"),
    "typed": ("typed.patch.gz", "620e9c1c142f59fcb14ea5151535948c557a298f3c76d48b641fdc42ba42440b"),
    "producer": ("producer.patch.gz", "b8f57ff22663e072f7b3a0b4a4fd5eea75113aa94bacf7fd477be74638d65931"),
    "forward": ("forward.patch.gz", "f98a8878bf602a7edd1af77962a907c5ff8d054eb9f7c2333352ac861148e688"),
}
KEYS = {
    "proof": "0c278dde29d311b2717d2fae9ea449f1a40924d0af22f1ac50ed6e8313f39626",
    "condition": "a7357834a5442ae715d54bed8617d16da3a79a17a2a29d43ac55aa5a63f74bcf",
    "private": "4d3fe2cebc41ea1850556465a4ef285ba1c638414aa078cdb294a4a5791676e3",
    "compose": "09136f35c9856e854c61834795dd447d14303cb7e671c19f6602523a32a21703",
    "inline": "8da249248c56056af03813959de0c89cdb511639f4b50fca1a95678e55fa65f3",
    "chain": "21ba0782a53073c8c98cef26bad19f0f6c5fb957fa08585182db54bb07dda7c4",
    "helpers": "5faadbd358167910d6182b02ce425344b9d150d29371352dc0ecd905caed7f5b",
    "typed": "3749bbf46f749ee326be6c0fb090c3fbc010005d0bdc166a3a5faa97a6359afd",
    "producer": "f83b40a4cd9a18d02bc7e89135e29b3340c95dee45fd62e3df2c9d28f73f0d86",
    "forward": "d444c508afd8762539f2e35408137be66e46a750fe5b95156effe6881d76bc12",
}


def key(directory):
    return subprocess.check_output([directory / "scripts/compiler-key.sh"], cwd=directory, text=True).strip()


def measured():
    return read(ARCHIVE / "reversed.json")["freeze"]["version"]["inputs"]


def original_index():
    saved = ROOT / INDEX
    if saved.exists():
        return saved.read_text()
    return subprocess.check_output(["git", "ls-tree", "-r", BASE, "--", "lib"], cwd=REPO, text=True)


def restore(dest, include_study=True, version="shared"):
    require(not dest.is_relative_to(ROOT), "choose a new directory outside the repository")
    base = BASE if version == "shared" else PROOF_BASE
    # Each change after the prover merge builds on the preceding verified inputs.
    chain = tuple(KEYS)
    layers = (version,) if version == "shared" else chain[: chain.index(version) + 1]
    archive = subprocess.check_output(
        ["git", "archive", base, "lib", "core", "boot/disp-boot", "scripts", "bin/disp"], cwd=REPO
    )
    dest.mkdir(parents=True)
    with tarfile.open(fileobj=io.BytesIO(archive)) as files:
        files.extractall(dest, filter="data")
    for layer in layers:
        path, expected = LAYERS[layer]
        changes = gzip.decompress((HERE / "results" / path).read_bytes())
        require(hashlib.sha256(changes).hexdigest() == expected, "different source patch")
        subprocess.run(["patch", "-s", "-p1", "-F0", "--batch"], cwd=dest, input=changes, check=True)
        wanted = measured() if layer == "shared" else KEYS[layer]
        require(key(dest) == wanted, f"reconstructed compiler differs at {layer}")
    if include_study:
        (dest / INDEX).write_text(original_index())
        shutil.copytree(HERE, dest / "bench/transfer", ignore=shutil.ignore_patterns("__pycache__"))


def compiler_source(folder, version):
    require(not folder.is_relative_to(ROOT), "use a disposable build directory")
    if key(ROOT) != KEYS[version]:
        restore(folder, include_study=False, version=version)
        return
    folder.mkdir(parents=True)
    for name in ("lib", "core", "scripts", "boot/disp-boot"):
        shutil.copytree(ROOT / name, folder / name, ignore=shutil.ignore_patterns("__pycache__", "target"))


@contextmanager
def library(version="shared"):
    """Check historical source selection even after new library definitions land."""
    expected = measured() if version == "shared" else KEYS[version]
    if key(ROOT) == expected:
        yield ROOT
    else:
        with tempfile.TemporaryDirectory(prefix="disp-sources-") as work:
            dest = Path(work) / version
            restore(dest, include_study=False, version=version)
            yield dest


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("destination", type=Path)
    parser.add_argument("--version", choices=LAYERS, default="shared")
    args = parser.parse_args()
    target = args.destination.resolve()
    restore(target, version=args.version)
    print(f"Verified measured sources in {target}")
