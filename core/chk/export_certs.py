#!/usr/bin/env python
"""Write certificates and the locked kernel trees as standalone .dcert files (format in README.md)."""

import argparse
import json
import os
from pathlib import Path
import struct
import subprocess
from tempfile import TemporaryDirectory

ROOT = Path(__file__).resolve().parents[2]
LOCK = ROOT / "core/kernel.lock.json"
MAGIC = b"DCERT1\r\n"
LEAF, STEM_LEAF = 1, 2
PRELUDE = f'raw open use raw "{ROOT}/core/primitives.disp"\n'


class Dag:
    """Trees by index: 1 is leaf, 2 is stem(leaf), and later indices come from the exported words."""

    def __init__(self, words):
        self.nodes = [None, (), (LEAF,)]
        self.index = {(): LEAF, (LEAF,): STEM_LEAF}
        for word in words:
            tag, a, b = word & 3, word >> 2 & 0x7FFFFFFF, word >> 33
            self.nodes.append((a,) if tag == 1 else (a, b))
            self.index.setdefault(self.nodes[-1], len(self.nodes) - 1)

    def add(self, *children):
        if children not in self.index:
            self.index[children] = len(self.nodes)
            self.nodes.append(children)
        return self.index[children]

    def items(self, tree):
        """The elements of a list."""
        while tree != LEAF:
            head, tree = self.nodes[tree]
            yield head

    def encode(self, root):
        """The file for one tree, with children before parents and no unreachable nodes."""
        new, words, pending = {LEAF: LEAF, STEM_LEAF: STEM_LEAF}, [], [root]
        while pending:
            missing = [c for c in self.nodes[pending[-1]] if c not in new]
            if missing:
                pending += missing
                continue
            tree = pending.pop()
            if tree in new and tree != root:
                continue
            children = [new[c] for c in self.nodes[tree]]
            if children:
                words.append(len(children) | sum(c << 2 + 31 * i for i, c in enumerate(children)))
                new[tree] = len(words) + 2
        if not words:
            raise ValueError("a file cannot hold a bare leaf")
        return MAGIC + struct.pack(f"<{len(words)}Q", *words)


def build(compiler, source, entry):
    """Evaluate `entry` of a disp module and return its Dag and root index."""
    with TemporaryDirectory(prefix="dcert-") as tmp:
        driver, dag = Path(tmp) / "driver.disp", Path(tmp) / "out.dag"
        driver.write_text(source)
        command = [str(compiler), "build", "--raw", "--target=dag", f"--entry={entry}", "-o", str(dag), str(driver)]
        env = dict(os.environ, DISP_ROOT=str(ROOT))
        done = subprocess.run([ROOT / "scripts/capped.sh", *command], cwd=ROOT, env=env, capture_output=True, text=True)
        if done.returncode:
            raise SystemExit(f"export failed: {done.stdout[-2000:]}{done.stderr[-2000:]}")
        data = dag.read_bytes()
    words = struct.unpack(f"<{len(data) // 8}Q", data)
    return Dag(words), len(words) + 2


def write_kernel(compiler, path):
    """One list with every definition in the lock, among them check_cert."""
    names = ", ".join(json.loads(LOCK.read_text())["defs"])
    source = (
        f'{PRELUDE}'
        f'raw open use raw "{ROOT}/core/eff.disp"\n'
        f'raw open use raw "{ROOT}/core/store_buckets.disp"\n'
        f'raw open use raw "{ROOT}/core/sym_machine.disp"\n'
        f'raw open use raw "{ROOT}/core/kernel.disp"\n'
        f'raw kernel_trees := [{names}]\n'
    )
    dag, root = build(compiler, source, "kernel_trees")
    path.write_bytes(dag.encode(root))


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("module", type=Path, help="disp module with raw definitions of certificates")
    p.add_argument("names", nargs="+", help="certificates to export")
    p.add_argument("-o", "--out", type=Path, required=True, help="directory for kernel.dcert and NAME.dcert")
    p.add_argument("--compiler", type=Path, default=ROOT / "bin/disp")
    args = p.parse_args()
    args.out.mkdir(parents=True, exist_ok=True)
    compiler = args.compiler.resolve()
    write_kernel(compiler, args.out / "kernel.dcert")
    source = f'{PRELUDE}raw open use raw "{args.module.resolve()}"\nraw certs := [{", ".join(args.names)}]\n'
    dag, root = build(compiler, source, "certs")
    for name, cert in zip(args.names, dag.items(root), strict=True):
        (args.out / f"{name}.dcert").write_bytes(dag.encode(cert))


if __name__ == "__main__":
    main()
