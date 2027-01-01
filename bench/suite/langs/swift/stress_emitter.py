#!/usr/bin/env python
"""Emit Swift scale_funcs sources."""

import argparse
import json
import os
from pathlib import Path

M64 = 0xFFFFFFFFFFFFFFFF


def seed_mask(seed: int, idx: int) -> int:
    if not seed:
        return 0
    x = ((seed * 0x9E3779B97F4A7C15) ^ ((idx + 1) * 0x517CC1B727220A95)) & M64
    return ((x ^ (x >> 29)) & M64) or 1


def u64_lit(val: int, mask: int, hex_format: bool = False) -> str:
    v = val & M64
    if not mask:
        return f"0x{v:x}" if hex_format else str(v)
    return f"(UInt64(0x{v ^ mask:016x}) ^ UInt64(0x{mask:016x}))"


def emit(shared, declaration, call, *, types=False):
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--funcs", type=int, required=True)
    parser.add_argument("--modules", type=int, required=True)
    parser.add_argument("--out-dir", type=Path, required=True)
    parser.add_argument("--edit", choices=("none", "leaf", "shared", "bad"), default="none")
    parser.add_argument("--seed", type=int, default=None)
    args = parser.parse_args()
    seed = args.seed if args.seed is not None else int(os.environ.get("DISP_STRESS_SEED", "0") or "0")
    n, modules = max(1, args.funcs), max(1, args.modules)
    root = args.out_dir.resolve()
    root.mkdir(parents=True, exist_ok=True)
    entry = root / "main.swift"
    files = {}
    main = ["let seed = CommandLine.arguments.dropFirst().first.flatMap(UInt64.init) ?? 1"]
    main.append("var acc: UInt64 = 0" if types else "var acc = seed")
    for m in range(modules):
        lo, hi = m * n // modules, (m + 1) * n // modules
        lines = [shared(args.edit == "shared")] if m == 0 else []
        for i in range(lo, hi):
            edit = args.edit if i == n - 1 else "none"
            lines.append(declaration(i, edit, seed_mask(seed, i)))
            main.append(call(i))
        files[root / f"mod_{m}.swift"] = "\n".join(lines)
    main.append('print(("0000000000000000" + String(acc, radix: 16)).suffix(16))')
    files[entry] = "\n".join(main) + "\n"
    for path, text in files.items():
        if not path.exists() or path.read_text() != text:
            path.write_text(text)
    sources = [str(entry)] + [str(p) for p in files if p != entry]
    loc = sum(bool(line.strip()) for text in files.values() for line in text.splitlines())
    print(json.dumps(dict(entry=str(entry), sources=sources, funcs=n, modules=modules, loc=loc)))


def shared(changed):
    c = 0xBF58476D1CE4E5B9 if changed else 0x9E3779B97F4A7C15
    return f"""func sharedMix(_ x: UInt64, _ k: UInt64) -> UInt64 {{
    let a = (x ^ (x >> 13)) &+ k &+ 0x{c:x}
    let b = (a ^ (a << 7)) &+ (k &* 3 &+ 1)
    return b ^ (b >> 17)
}}
"""


def declaration(i, edit, mask=0):
    k = i * 17 + 3 + (edit == "leaf")
    arg = '"bad"' if edit == "bad" else u64_lit(k, mask)
    return f"""func fn_{i}(_ x: UInt64) -> UInt64 {{
    let v0 = sharedMix(x, {arg})
    let v1 = (v0 ^ (v0 >> 11)) &+ {i * 31 + 7}
    let v2 = (v1 & 1) == 0
        ? (v1 &+ {i * 13 + 5}) ^ (v1 << 5)
        : (v1 ^ {i * 29 + 11}) &+ (v1 >> 3)
    return v2 ^ (v2 >> 19)
}}
"""


def call(i):
    return f"acc = fn_{i}(acc) ^ ((acc << 1) &+ {i})"


if __name__ == "__main__":
    emit(shared, declaration, call)
