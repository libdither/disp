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
MIN_SOURCES = ["primitives", "min_kernel"]
MIN_LABEL = "core/{primitives,min_kernel}.disp"
SKIP_DEFS = {"select_lazy", "is_succ", "tree_lt"}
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


def _strip_comments(source):
    return "\n".join(re.sub(r'"(?:[^"\\]|\\.)*"|//.*$', "", line) for line in source.splitlines())


def _extract_leading_pi_binders(ty_text):
    """Extract parameter names from leading `{x : T, y : U} -> ...` groups (mirroring `peel_pi_groups`)."""
    params = []
    i, n = 0, len(ty_text)
    while i < n:
        while i < n and ty_text[i].isspace():
            i += 1
        if i >= n or ty_text[i] != "{":
            break
        depth, start = 0, i + 1
        while i < n:
            if ty_text[i] == "{":
                depth += 1
            elif ty_text[i] == "}":
                depth -= 1
                if depth == 0:
                    break
            i += 1
        if depth != 0:
            break
        group = ty_text[start:i]
        i += 1
        # Split top-level comma-separated `name : type` entries inside `{ ... }`.
        bdepth, pdepth, seg_start = 0, 0, 0
        for j, ch in enumerate(group + ","):
            if ch == "{":
                bdepth += 1
            elif ch == "}":
                bdepth -= 1
            elif ch == "(":
                pdepth += 1
            elif ch == ")":
                pdepth -= 1
            elif ch == "," and bdepth == 0 and pdepth == 0:
                seg = group[seg_start:j].strip()
                m = re.match(r"(\w+)\s*:", seg)
                if m:
                    params.append(m.group(1))
                seg_start = j + 1
        while i < n and ty_text[i].isspace():
            i += 1
        if ty_text[i:i + 2] == "->":
            i += 2
        else:
            break
    return params


def extract_decl_params(text, pos, allow_doc=True):
    """Given `pos` right after a decl name in comment-stripped source, return `(matched, params, end_pos)`.

    Supports `:= {a, b} =>`, `: T := {a, b} =>`, and `: {a : A, b : B} -> R :=> [{c} =>]`.
    """
    n = len(text)
    i = pos
    while i < n and text[i].isspace():
        i += 1
    is_doc = text[i:i + 2] == "::"
    if is_doc and not allow_doc:
        return False, [], pos
    ty_text = None
    if text[i:i + 2] == ":=":
        is_arrow = text[i:i + 3] == ":=>"
        i += 3 if is_arrow else 2
    elif is_doc or (i < n and text[i] == ":"):
        i += 2 if is_doc else 1
        ty_start = i
        bdepth, pdepth = 0, 0
        while i < n:
            ch = text[i]
            if ch == "{":
                bdepth += 1
            elif ch == "}":
                bdepth -= 1
            elif ch == "(":
                pdepth += 1
            elif ch == ")":
                pdepth -= 1
            elif bdepth == 0 and pdepth == 0 and text[i:i + 2] == ":=":
                break
            i += 1
        if text[i:i + 2] != ":=":
            return False, [], pos
        ty_text = text[ty_start:i]
        is_arrow = text[i:i + 3] == ":=>"
        i += 3 if is_arrow else 2
    else:
        return False, [], pos
    params = _extract_leading_pi_binders(ty_text) if (is_arrow and ty_text is not None) else []
    while i < n and text[i].isspace():
        i += 1
    m = re.match(r"\{\s*([A-Za-z_]\w*(?:\s*,\s*[A-Za-z_]\w*)*\s*,?)?\s*\}\s*=>", text[i:])
    if m:
        if m.group(1):
            params.extend(s.strip() for s in m.group(1).split(",") if s.strip())
        i += m.end()
    return True, params, i


def impl_methods(source):
    text = _strip_comments(source)
    methods = {}
    depth = 0
    in_impl = None
    i, n = 0, len(text)
    line_start = True
    while i < n:
        if line_start:
            line_start = False
            if depth == 0:
                head = re.match(r"[ \t]*(?:raw\s+)?impl\s+(\w+)\s*\{", text[i:])
                if head:
                    in_impl = head.group(1)
                    depth = 1
                    i += head.end()
                    continue
            elif depth == 1 and in_impl is not None:
                decl = re.match(r"[ \t]*(?:raw\s+)?(rec\s+)?(\w+)\b", text[i:])
                if decl and decl.group(2) not in ("let", "open", "export", "test", "impl", "raw"):
                    ok, params, end_pos = extract_decl_params(text, i + decl.end(), allow_doc=True)
                    if ok:
                        methods[f"{in_impl}.{decl.group(2)}"] = (params, 0 if decl.group(1) else None)
                        i = end_pos
                        continue
        ch = text[i]
        if ch == "{":
            depth += 1
        elif ch == "}":
            depth -= 1
            if depth == 0:
                in_impl = None
        elif ch == "\n":
            line_start = True
        i += 1
    return methods


def parse_raw_defs(path: Path):
    """Return ordered list of top-level `raw [rec] name [: T] :=` / `:=>` names in a disp file."""
    text = _strip_comments(path.read_text())
    names = []
    for m in re.finditer(r"^[ \t]*raw\s+(?:rec\s+)?(\w+)\b", text, re.M):
        name = m.group(1)
        if name in ("let", "open", "export", "impl", "given", "mutual") or name in SKIP_DEFS:
            continue
        ok, _, _ = extract_decl_params(text, m.end())
        if ok and name not in names:
            names.append(name)
    return names


def unpair_list(node, count):
    out = []
    cur = node
    for _ in range(count):
        assert len(cur.children) == 2, f"expected cons cell, got arity {len(cur.children)}"
        out.append(cur.children[0])
        cur = cur.children[1]
    return out


class Export:
    def __init__(self, roots, data, ext=False, target=None, *, min_defs=None):
        self.ext = ext
        self.min_kernel = min_defs is not None
        self.module = "Ext" if ext else "Min" if self.min_kernel else "Kernel"
        self.target = "check_power_cert" if ext else target or "check_cert"
        self.label = "core/power_kernels.disp" if ext else MIN_LABEL if self.min_kernel else LABEL
        if self.min_kernel:
            def_names, def_nodes, self.nodes = min_defs
            self.source = "\n".join((ROOT / f"{s}.disp").read_text() for s in MIN_SOURCES)
            self.methods = {}
            self.core = dict(zip(def_names, def_nodes))
            self.defs = self.core
            self.root = self.defs[self.target]
            self.reuse = {}
        else:
            self.source = "\n".join((ROOT / f"{s}.disp").read_text()
                                    for s in SOURCES + (["power_kernels"] if ext else []))
            self.methods = impl_methods((ROOT / "kernel.disp").read_text())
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
                elif name not in SKIP_DEFS and ("." not in name or name in self.methods):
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
        sys.setrecursionlimit(max(sys.getrecursionlimit(), depth + 256))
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
        prefix = "en" if self.ext else "mn" if self.min_kernel else "n"
        for node in order:
            if node in self.names:
                continue
            if (refs[node] >= 2 and node.depth >= 2) or (node.depth >= 20 and node.depth % 12 == 0):
                self.names[node] = prefix + str(self.shared)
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
            lines.extend([f"  Source: {self.label} (reuses `KernelTree` for all core nodes)",
                          f"  Root ({self.target}) SHA-256: {self.root.key}",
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
            handlers = {k: hashes[k] for k in ("check_power", "dispatch_tier")}
            stacks = {k: dict(sha256=hashes[k], **row) for k, row in tiers.items()}
            obj = dict(schemaVersion=2, source=self.label, rootDef=self.target, rootSha256=self.root.key,
                       handlers=handlers, stacks=stacks, sharedDagBindings=self.shared, exportedDefs=len(hashes))
        elif self.min_kernel:
            files = [f"core/{s}.disp" for s in MIN_SOURCES]
            obj = dict(schemaVersion=1, source=files[-1], sources=files, primitives=files[0],
                       root=self.target, rootSha256=self.root.key, handlers={"dispatch_row": hashes["dispatch_row"]},
                       uniqueNodes=self.unique, sharedDagBindings=self.shared, exportedDefs=len(hashes), defs=hashes)
        else:
            files = [f"core/{s}.disp" for s in SOURCES]
            handlers = {"dispatch_row": hashes["dispatch_row"]}
            stacks = {f"H_{row}": dict(sha256=hashes[f"H_{row}"], row=f"ROW_{row}") for row in ROWS}
            obj = dict(schemaVersion=3, source=files[-1], sources=files, primitives=files[0],
                       root=self.target, rootSha256=self.root.key, handlers=handlers, stacks=stacks,
                       uniqueNodes=self.unique, sharedDagBindings=self.shared, exportedDefs=len(hashes), defs=hashes)
        return json.dumps(obj, ensure_ascii=False, indent=2) + "\n"

    def outputs(self, lift=True):
        lock_name = "power_kernels.lock.json" if self.ext else "min_kernel.lock.json" if self.min_kernel else "kernel.lock.json"
        outputs = {lock_name: self.lock(),
                   f"lean/{self.module}Tree.lean": self.render(True),
                   f"rocq/{self.module}Tree.v": self.render(False)}
        if lift:
            from lift import generate
            outputs[f"lean/{self.module}Lift.lean"], outputs[f"rocq/{self.module}Lift.v"] = generate(self)
        return outputs


def build_min_export(compiler: Path):
    def_names = []
    for s in MIN_SOURCES:
        for n in parse_raw_defs(ROOT / f"{s}.disp"):
            if n not in def_names:
                def_names.append(n)
    with TemporaryDirectory(prefix="disp-min-exp-") as tmp:
        driver = Path(tmp) / "min_driver.disp"
        dag = Path(tmp) / "min.dag"
        entries = ", ".join(def_names)
        driver.write_text(
            f'raw open use raw "{ROOT / "primitives.disp"}"\n'
            f'raw open use raw "{ROOT / "min_kernel.disp"}"\n'
            f'raw min_bundle := [{entries}]\n'
        )
        subprocess.run(
            [str(compiler.resolve()), "build", "--raw", "--target=dag", "--entry=min_bundle", "-o", str(dag), str(driver)],
            cwd=ROOT.parent, check=True, timeout=180,
        )
        nodes = unpack(dag.read_bytes())
    def_nodes = unpair_list(nodes[-1], len(def_names))
    return Export(None, None, False, None, min_defs=(def_names, def_nodes, nodes))


def main():
    p = argparse.ArgumentParser(description=__doc__)
    p.add_argument("--compiler", type=Path, default=ROOT.parent / "bin/disp")
    p.add_argument("--check", action="store_true")
    p.add_argument("--write-proofs", action="store_true",
                   help="write generated Lean/Rocq files while still checking lockfiles under --check")
    p.add_argument("--ext", action="store_true")
    p.add_argument("--min", dest="min_kernel", action="store_true",
                   help="export the minimal Layer 1 reference kernel (`core/min_kernel.disp`)")
    p.add_argument("--no-lift", action="store_true")
    p.add_argument("--def", dest="target")
    args = p.parse_args()
    if args.ext and args.min_kernel:
        p.error("--ext and --min are mutually exclusive")
    if (args.ext or args.min_kernel) and args.target:
        p.error("the extension and minimal exports need the complete kernel")
    if args.min_kernel:
        export = build_min_export(args.compiler)
    else:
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
