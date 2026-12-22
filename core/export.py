#!/usr/bin/env python
"""Render the native frontend's trees and derivations independently for Lean and Rocq."""

import argparse
import hashlib
import json
from pathlib import Path
import re
import struct
import subprocess
import sys
from tempfile import TemporaryDirectory

ROOT = Path(__file__).resolve().parent
STORE = "store_flat" if "store_flat.disp" in (ROOT / "kernel.disp").read_text() else "store_buckets"
SOURCES = ["primitives", "eff", STORE, "sym_machine", "kernel"]
LABEL = "core/{" + ",".join(SOURCES) + "}.disp"
ROWS = "PURE BASE IND DATA ELIM FIX FULL HYBRID INTENSIONAL".split()


def sha(s):
    return hashlib.sha256(s.encode()).hexdigest()


class Tree:
    __slots__ = ("children", "key", "depth", "size")

    def __init__(self, *children):
        self.children = children
        self.key = sha(":".join(["LSF"[len(children)], *(c.key for c in children)]))
        self.depth = 1 + max((c.depth for c in children), default=-1)
        self.size = min(10**9, 1 + sum(c.size for c in children))


def unpack(data):
    leaf = Tree()
    nodes = [None, leaf, Tree(leaf)]
    for (word,) in struct.iter_unpack("<Q", data):
        tag = word & 3
        a = (word >> 2) & 0x7fff_ffff
        b = word >> 33
        if not 0 < a < len(nodes) or not (tag == 1 and b == 0 or tag == 2 and 0 < b < len(nodes)):
            raise ValueError("invalid proof DAG")
        nodes.append(Tree(nodes[a]) if tag == 1 else Tree(nodes[a], nodes[b]))
    return nodes


def impl_methods(source):
    methods = {}
    depth = 0
    for line in source.splitlines():
        line = re.sub(r'"(?:[^"\\]|\\.)*"|//.*$', "", line)
        if depth == 0:
            head = re.match(r"\s*(?:raw\s+)?impl\s+(\w+)\s*\{", line)
            if not head:
                continue
            name = head[1]
        elif depth == 1:
            decl = re.match(r"\s*(rec\s+)?(\w+)\s*:=\s*(?:\{([^}]*)\}\s*=>)?", line)
            if decl:
                params = [s.strip() for s in (decl[3] or "").split(",") if s.strip()]
                methods[f"{name}.{decl[2]}"] = (params, 0 if decl[1] else None)
        depth += line.count("{") - line.count("}")
    return methods


class Export:
    def __init__(self, roots, data, ext=False, target=None):
        self.ext = ext
        self.module = "Ext" if ext else "Kernel"
        self.target = "check_power" if ext else target or "check_cert"
        self.label = "core/power_kernels.disp" if ext else LABEL
        self.source = "\n".join((ROOT / f"{s}.disp").read_text()
                                for s in SOURCES + (["power_kernels"] if ext else []))
        self.methods = impl_methods(self.source)
        self.nodes = unpack(data)
        core, extra = {}, {}
        for record in roots.splitlines():
            path, name, idx = record.split()
            n = int(idx)
            if not 0 < n < len(self.nodes):
                raise ValueError(f"invalid root {record}")
            if path == "core/power_kernels.disp":
                if "." not in name:
                    extra.setdefault(name, self.nodes[n])
            elif name not in ("select_lazy", "is_succ", "tree_lt") and ("." not in name or name in self.methods):
                core.setdefault(name, self.nodes[n])
        pos = [k.replace(".", "_") for k in core].index(target or "check_cert")
        self.core = dict(list(core.items())[:pos+1])
        self.defs = extra if ext else self.core
        self.root = next(node for k, node in self.defs.items() if k.replace(".", "_") == self.target)
        self.reuse = {}
        if ext:
            for name, node in self.core.items():
                self.reuse.setdefault(node, "KernelTree.t_" + name.replace(".", "_"))
        self.names, self.items = {}, []
        # Unary fuel literals can exceed Python's default recursion limit.
        depth = max(node.depth for node in self.defs.values())
        sys.setrecursionlimit(max(sys.getrecursionlimit(), depth + 128))
        self.schedule()

    def schedule(self):
        refs, order = {}, []

        def visit(node):
            refs[node] = refs.get(node, 0) + 1
            if refs[node] == 1 and node not in self.reuse:
                for child in node.children:
                    visit(child)
                order.append(node)

        for name, node in self.defs.items():
            self.names.setdefault(node, "t_" + name.replace(".", "_"))
            visit(node)
        self.unique = len(refs)
        self.shared = 0
        for node in order:
            if node in self.names:
                continue
            if (refs[node] >= 2 and node.depth >= 2) or (node.depth >= 20 and node.depth % 12 == 0):
                self.names[node] = ("en" if self.ext else "n") + str(self.shared)
                self.shared += 1

        scheduled = set()

        def dependencies(node):
            if node in scheduled or node in self.reuse:
                return
            for child in node.children:
                dependencies(child)
            if node in self.names and not self.names[node].startswith("t_"):
                scheduled.add(node)
                self.items.append((self.names[node], node, None))

        for k, node in self.defs.items():
            name = "t_" + k.replace(".", "_")
            ref = self.reuse.get(node, self.names[node])
            if ref == name:
                dependencies(node)
                scheduled.add(node)
            self.items.append((name, node, ref if name != ref else None))

    def render(self, lean):
        name = self.module + "Tree"
        lines = ["/-" if lean else "(*", "  AUTO-GENERATED BY `core/export.py` — DO NOT EDIT BY HAND."]
        if self.ext:
            equation = "`check_power = check_eff`" if lean else "check_power = check_eff"
            lines.extend([f"  Source: {self.label} (reuses `KernelTree` for all core nodes)",
                          f"  Root ({equation}) SHA-256: {self.root.key}",
                          f"  Extension DAG nodes: {self.shared} shared bindings, {len(self.defs)} exported defs"])
        else:
            lines.extend([f"  Sources: {self.label} (root: {self.target})",
                          f"  Root SHA-256: {self.root.key}",
                          f"  Reachable unique DAG nodes: {self.unique} ({self.shared} shared internal bindings, {len(self.defs)} exported defs)"])
        if lean:
            lines.extend(["-/", "import Tree"] + (["import KernelTree"] if self.ext else []))
            lines.extend(["", "namespace DispCore", f"namespace {name}", ""])
            if not self.ext:
                lines.extend([f'def kernelHash : String := "{self.root.key}"', ""])
        else:
            imports = "Tree KernelTree" if self.ext else "Tree"
            lines.extend(["*)", f"From DispCore Require Import {imports}.", "", f"Module {name}.", ""])
        emitted = dict(self.reuse)
        constructors = ["Tree.leaf", "Tree.stem", "Tree.fork"] if lean else ["TLeaf", "TStem", "TFork"]

        def expr(tree):
            if tree in emitted:
                return emitted[tree]
            args = [expr(x) for x in tree.children]
            return "(" + " ".join([constructors[len(args)], *args]) + ")" if args else constructors[0]

        def emit(k, rhs):
            lines.append(f"def {k} : Tree := {rhs}" if lean else f"Definition {k} : Tree := {rhs}.")

        for k, node, alias in self.items:
            emit(k, alias or expr(node))
            if not alias:
                emitted[node] = k
        if not self.ext:
            lines.append("")
            emit("t_B", "t_" + self.target)
        lines.extend(["", f"end {name}", "end DispCore", ""] if lean else ["", f"End {name}.", ""])
        return "\n".join(lines)

    def lock(self):
        hashes = {k: node.key for k, node in self.defs.items()}
        if self.ext:
            tiers = json.loads((ROOT / "tiers.json").read_text())
            handlers = {"dispatch_tier": hashes["dispatch_tier"]}
            stacks = {k: dict(sha256=hashes[k], **row) for k, row in tiers.items()}
            obj = dict(schemaVersion=2, source=self.label, rootDef=self.target, rootSha256=self.root.key,
                       handlers=handlers, stacks=stacks, sharedDagBindings=self.shared, exportedDefs=len(hashes))
        else:
            files = [f"core/{s}.disp" for s in SOURCES]
            handlers = {"dispatch_row": hashes["dispatch_row"]}
            stacks = {f"H_{row}": dict(sha256=hashes[f"H_{row}"], row=f"ROW_{row}") for row in ROWS}
            obj = dict(schemaVersion=3, source=files[-1], sources=files, primitives=files[0],
                       root=self.target, rootSha256=self.root.key, handlers=handlers, stacks=stacks,
                       uniqueNodes=self.unique, sharedDagBindings=self.shared, exportedDefs=len(hashes), defs=hashes)
        return json.dumps(obj, ensure_ascii=False, indent=2) + "\n"

    def outputs(self, lift=True):
        outputs = {"power_kernels.lock.json" if self.ext else "kernel.lock.json": self.lock(),
                   f"lean/{self.module}Tree.lean": self.render(True),
                   f"rocq/{self.module}Tree.v": self.render(False)}
        if lift:
            from lift import generate
            outputs[f"lean/{self.module}Lift.lean"], outputs[f"rocq/{self.module}Lift.v"] = generate(self)
        return outputs


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--compiler", type=Path, default=ROOT.parent / "bin/disp")
    p.add_argument("--check", action="store_true")
    p.add_argument("--write-proofs", action="store_true",
                   help="write generated Lean/Rocq files while still checking lockfiles under --check")
    p.add_argument("--ext", action="store_true")
    p.add_argument("--no-lift", action="store_true")
    p.add_argument("--def", dest="target")
    args = p.parse_args()
    if args.ext and args.target:
        p.error("the extension needs the complete kernel")
    with TemporaryDirectory() as tmp:
        path = Path(tmp) / "trees"
        run = subprocess.run([args.compiler.resolve(), "core-export", "--trees", path] + (["--ext"] if args.ext else []),
                             cwd=ROOT.parent, check=True, text=True, stdout=subprocess.PIPE, timeout=240)
        export = Export(run.stdout, path.read_bytes(), args.ext, args.target)
    generated = export.outputs(not args.no_lift)
    stale = []
    if args.check:
        for rel, content in generated.items():
            if not rel.endswith(".lock.json"):
                continue
            dest = ROOT / rel
            if not dest.exists() or dest.read_bytes() != content.encode():
                stale.append(rel)
    if stale:
        raise SystemExit("Missing or stale lockfiles: " + ", ".join(stale))
    for rel, content in generated.items():
        if args.check and (rel.endswith(".lock.json") or not args.write_proofs):
            continue
        (ROOT / rel).write_text(content)
    print(f"{export.target} sha256={export.root.key} ({len(export.defs)} definitions)")


if __name__ == "__main__":
    main()
