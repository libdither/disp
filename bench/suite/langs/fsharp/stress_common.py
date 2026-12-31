#!/usr/bin/env python
"""Generate fsharp compile-stress sources, preserving untouched file timestamps."""

import argparse
import json
from pathlib import Path


def emit(module_source, main_source):
    parser = argparse.ArgumentParser()
    parser.add_argument("--funcs", type=int, required=True)
    parser.add_argument("--modules", type=int, required=True)
    parser.add_argument("--out-dir", type=Path, required=True)
    parser.add_argument("--edit", choices=["none", "leaf", "shared", "bad"], default="none")
    args = parser.parse_args()
    n, m = max(1, args.funcs), max(1, args.modules)
    root = args.out_dir.resolve()
    root.mkdir(parents=True, exist_ok=True)
    sources = []
    loc = 0

    def write(name, text):
        nonlocal loc
        path = root / f"{name}.fs"
        if not path.exists() or path.read_text() != text:
            path.write_text(text)
        sources.append(str(path))
        loc += len(text.splitlines())

    size, extra = divmod(n, m)
    start = 0
    for j in range(m):
        end = start + size + (j < extra)
        indices = range(start, end)
        text = module_source(j, indices, args.edit == "shared", n - 1 if args.edit == "leaf" else -1,
                             j == m - 1 and args.edit == "bad")
        write(f"Mod{j}", text)
        start = end
    write("Main", main_source(min(n, m)))
    print(json.dumps(dict(entry=sources[-1], sources=sources, funcs=n, modules=m, loc=loc)))


def main_source(count):
    lines = ["module Main", "", "[<EntryPoint>]", "let main (args: string[]) =",
             "    let mutable acc = if args.Length = 0 then 1UL else uint64 args[0]"]
    for j in range(count):
        lines.append(f"    acc <- Mod{j}.run acc")
    return "\n".join(lines) + '\n    printfn "%016x" acc\n    0\n'
