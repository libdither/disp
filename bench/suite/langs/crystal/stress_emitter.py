#!/usr/bin/env python
"""Emit Crystal scale_funcs sources."""

import argparse
import json
from pathlib import Path


def emit(shared, declaration, call, *, types=False):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--funcs", type=int, required=True)
    parser.add_argument("--modules", type=int, required=True)
    parser.add_argument("--out-dir", type=Path, required=True)
    parser.add_argument("--edit", choices=("none", "leaf", "shared", "bad"), default="none")
    args = parser.parse_args()
    n, modules = max(1, args.funcs), max(1, args.modules)
    root = args.out_dir.resolve()
    root.mkdir(parents=True, exist_ok=True)
    entry = root / "main.cr"
    files = {}
    main = [f'require "./mod_{m}"' for m in range(modules)]
    main.append("seed = ARGV[0]?.try(&.to_u64) || 1_u64")
    main.append("acc = 0_u64" if types else "acc = seed")
    for m in range(modules):
        lo, hi = m * n // modules, (m + 1) * n // modules
        lines = [shared(args.edit == "shared")] if m == 0 else []
        for i in range(lo, hi):
            edit = args.edit if i == n - 1 else "none"
            lines.append(declaration(i, edit))
            main.append(call(i))
        files[root / f"mod_{m}.cr"] = "\n".join(lines)
    main.append("puts acc.to_s(16).rjust(16, '0')")
    files[entry] = "\n".join(main) + "\n"
    for path, text in files.items():
        if not path.exists() or path.read_text() != text:
            path.write_text(text)
    sources = [str(entry)] + [str(p) for p in files if p != entry]
    loc = sum(bool(line.strip()) for text in files.values() for line in text.splitlines())
    print(json.dumps(dict(entry=str(entry), sources=sources, funcs=n, modules=modules, loc=loc)))


def shared(changed):
    c = 0xBF58476D1CE4E5B9 if changed else 0x9E3779B97F4A7C15
    return f"""def shared_mix(x : UInt64, k : UInt64)
  a = (x ^ (x >> 13)) &+ k &+ 0x{c:x}_u64
  b = (a ^ (a << 7)) &+ (k &* 3_u64 &+ 1_u64)
  b ^ (b >> 17)
end
"""


def declaration(i, edit):
    k = i * 17 + 3 + (edit == "leaf")
    arg = '"bad"' if edit == "bad" else f"{k}_u64"
    return f"""def fn_{i}(x : UInt64)
  v0 = shared_mix(x, {arg})
  v1 = (v0 ^ (v0 >> 11)) &+ {i * 31 + 7}_u64
  v2 = if v1.even?
         (v1 &+ {i * 13 + 5}_u64) ^ (v1 << 5)
       else
         (v1 ^ {i * 29 + 11}_u64) &+ (v1 >> 3)
       end
  v2 ^ (v2 >> 19)
end
"""


def call(i):
    return f"acc = fn_{i}(acc) ^ ((acc << 1) &+ {i}_u64)"


if __name__ == "__main__":
    emit(shared, declaration, call)
