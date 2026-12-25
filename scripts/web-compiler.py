#!/usr/bin/env python
"""Package the native frontend and its verified modules for the browser worker."""

import argparse
import gzip
import hashlib
import json
import os
from pathlib import Path
import subprocess
from tempfile import TemporaryDirectory

ROOT = Path(__file__).resolve().parents[1]
SOURCE = Path(__file__).with_suffix(".disp").resolve()
OUTPUT = ROOT / "website/static/kernel.snap"


def vfs_hash():
    files = [ROOT / "IDEAS.disp", *(ROOT / "core").glob("*.lock.json")]
    for directory in ("lib", "core", "archive/live-kernel"):
        files.extend((ROOT / directory).rglob("*.disp"))
    digest = hashlib.sha256()
    for p in sorted(files, key=str):
        if not p.name.startswith("__site_example_"):
            digest.update(f"/{p.relative_to(ROOT).as_posix()}\0".encode() + p.read_bytes() + b"\0")
    return digest.hexdigest()


def pack(data, roots):
    header = {
        "version": 2, "vfs": vfs_hash(), "source": hashlib.sha256(SOURCE.read_bytes()).hexdigest(),
        "roots": roots, "sha256": hashlib.sha256(data).hexdigest(),
    }
    return json.dumps(header, separators=(",", ":")).encode() + b"\n" + gzip.compress(data, mtime=0)


def check(image):
    line, payload = image.split(b"\n", 1)
    header = json.loads(line)
    data = gzip.decompress(payload)
    roots = header["roots"]
    if (len(data) % 8 or len(roots) != 9 or any(not 1 <= n < 3 + len(data) // 8 for n in roots)
            or pack(data, roots).split(b"\n", 1)[0] != line):
        raise ValueError("stale or invalid playground image. Run scripts/web-compiler.py")
    print(f"Playground frontend and library verified ({len(data)//8} shared nodes)")
    return header


def main():
    parser = argparse.ArgumentParser()
    parser.add_argument("--compiler", type=Path, help="native compiler to build or reproduce the image")
    parser.add_argument("--out", type=Path, default=OUTPUT)
    parser.add_argument("--check", action="store_true")
    args = parser.parse_args()
    if args.check:
        stored = check(args.out.read_bytes())
        if args.compiler is None:
            return
    compiler = (args.compiler or ROOT / "bin/disp").resolve()
    with TemporaryDirectory(prefix="disp-web-") as tmp:
        dag, ids = Path(tmp) / "trees", Path(tmp) / "roots"
        before = vfs_hash()
        # Match the worker's cwd-relative keys, in-memory manifests and default proof policy.
        env = dict(os.environ, DISP_ROOT=str(ROOT), DISP_MOD_CACHE="0", DISP_PROOF_POLICY="")
        subprocess.run([compiler, "run", "--raw", "--allow-all-io", SOURCE, "--", dag, ids],
                       cwd=ROOT, env=env, check=True)
        data = pack(dag.read_bytes(), [int(i) for i in ids.read_text().split()])
        fresh = check(data)
        if vfs_hash() != before:
            raise ValueError("library changed during compilation")
        if args.check:
            # The header binds every root and the SHA-256 of the uncompressed DAG.
            if fresh != stored:
                raise ValueError("the native compiler did not reproduce the committed image")
        else:
            args.out.write_bytes(data)


if __name__ == "__main__":
    main()
